//! The packages that a package depends on.
//!
//! [`Elaborator::declare_extern_packages`] connects the tables of the checker to
//! the loaded interfaces. An item is then found by its path, which is its
//! identity in all packages. The first request for an item makes it from the
//! interface of its package:
//!
//! * [`defs`] gives a [`DefId`](crate::semi::ty::DefId) to each item that the
//!   session finds.
//! * [`items`] makes the types and the signatures of the items, and the traits and
//!   the impls. [`functions`] makes the bodies.
//! * [`table`] is the table type of the checker for the records and the
//!   signatures.
//!
//! Resolution reaches an item only through the name of its package, and only if
//! the item is `pub` (`ctxt::resolve_extern`). The items stay out of the printed
//! program and the export surface of the consumer.
//!
//! *agentic-note*: design-ir-demand

pub mod defs;
pub mod functions;
pub mod items;
pub mod table;

use std::collections::BTreeMap;
use std::rc::Rc;

use reussir_syntax::source::FileId;
use rustc_hash::FxHashSet;

use self::defs::ExternDefs;
use self::items::{BuiltinTrait, ExternItems};
use crate::ir_table::{Entries, PathId};
use crate::semi::ctxt::Elaborator;
use crate::semi::hir::interface::Loaded;
use crate::semi::lang::{LangItem, LangItemKind};
use crate::semi::resolve::DefKind;

/// One loaded dependency interface, ready to join elaboration: its `--extern`
/// name (the head of every declared path) and the interface. Header gating
/// (format, package name, reserved names) is the driver's job.
#[derive(Clone, Copy)]
pub struct ExternPackage<'p> {
    pub name: &'p str,
    pub interface: &'p Loaded<'p>,
    /// Consumer-cache [`FileId`] per entry of the interface's own file table
    /// (dense, indexed by producer file index). The driver appends the
    /// extern's re-anchored file table to the consumer's source cache and
    /// passes the resulting ids here, so every declared item's `file` lands
    /// in the consumer's id space — reports raised inside an imported body
    /// (cross-package monomorphization) and the debug locations of locally
    /// emitted instances then resolve against the dependency's sources.
    /// Empty when extern locations can never render (text-dump targets stop
    /// before monomorphization); the file of each item is then
    /// [`FileId::UNKNOWN`].
    pub files: &'p [FileId],
}

impl<'p> ExternPackage<'p> {
    /// The names of the packages that the paths of this interface start with.
    /// A path with one segment names an item of the compiler.
    fn named_packages(&self) -> impl Iterator<Item = &'p str> {
        let interface = self.interface;
        let paths = (0..interface.lens().paths).map(|index| PathId(index as u32));
        let parents = paths.filter_map(|id| interface.path_entry(id).ok()?.parent);
        let first = parents.filter_map(|id| interface.path_entry(id).ok());
        first
            .filter(|path| path.parent.is_none())
            .filter_map(|path| interface.name(path.last).ok())
    }
}

impl<'a, 'tcx> Elaborator<'a, 'tcx> {
    /// Report each package that an interface of `externs` names and that is
    /// not in `externs`. Returns whether there is one.
    pub(super) fn report_missing_packages(&mut self, externs: &[ExternPackage<'_>]) -> bool {
        let loaded: FxHashSet<&str> = externs.iter().map(|ext| ext.name).collect();
        let mut missing = BTreeMap::new();
        for ext in externs {
            for package in ext.named_packages().filter(|name| !loaded.contains(name)) {
                missing.entry(package).or_insert(ext.name);
            }
        }
        for (package, dependent) in &missing {
            self.error(
                None,
                format!(
                    "cannot find package `{package}`, which package `{dependent}` needs; \
                     add `--extern {package}=...`"
                ),
            );
        }
        !missing.is_empty()
    }

    /// Make the items of `externs` available under paths that start with the name
    /// of the package. Must run before the consumer's own items are declared.
    ///
    /// Each text interface is made in full, and its errors are reported here. The
    /// items of a binary interface are made at their first use.
    pub fn declare_extern_packages(&mut self, externs: &[ExternPackage<'a>]) {
        let defs = Rc::new(ExternDefs::new(self.interner, externs));
        let items = Rc::new(ExternItems::new(self.tcx, defs.clone()));
        self.defs.set_externs(defs);
        self.traits.set_externs(items.clone());
        self.records.set_externs(items.clone());
        self.functions.set_externs(items.clone());
        self.externs = Some(items.clone());

        for package in 0..externs.len() {
            self.declare_extern_lang_items(&items, package);
        }
        // A bound on a built-in trait resolves to the declaration in `core`.
        items.set_builtin_traits(self.traits.traits().map(|def| {
            let bound = self.lang.override_builtin(def.def, &self.traits);
            let bound = self.traits.trait_by_def(bound).expect("a trait");
            let (id, def) = (def.id, def.def);
            (self.defs.path(def).name(), BuiltinTrait { def, id, bound })
        }));

        for (package, ext) in externs.iter().enumerate() {
            self.extern_strings.extend(ext.interface.strings());
            self.extern_ffi_preludes.extend(items.ffi_preludes(package));
            if !ext.interface.is_on_demand() {
                items.make_all(package);
            }
        }
        self.report_extern_errors();
    }

    /// Bind the lang markers of a package into the session registry.
    fn declare_extern_lang_items(&mut self, items: &ExternItems<'a, 'tcx>, package: usize) {
        let markers = match items.defs.lang_items(package) {
            Ok(markers) => markers,
            Err(error) => return self.error(None, items.defs.cannot_read(package, &error)),
        };
        for (def, name) in markers {
            let Some(item) = LangItem::from_name(&name) else {
                let error = format!("unknown lang item `{name}`");
                self.error(None, items.defs.cannot_read(package, &error));
                continue;
            };
            let actual = match self.defs.info(def).kind {
                DefKind::Trait => LangItemKind::Trait,
                DefKind::Record => LangItemKind::Record,
                DefKind::Function => LangItemKind::Function,
            };
            self.declare_lang(item, def, actual, None);
        }
    }

    /// Report the errors in the items of the loaded packages that the session made
    /// since the last call.
    pub fn report_extern_errors(&mut self) {
        let errors = self.externs.as_ref().map(|externs| externs.take_errors());
        for error in errors.into_iter().flatten() {
            self.error(None, error);
        }
    }
}

#[cfg(test)]
mod tests {
    use std::cell::RefCell;
    use std::sync::Arc;

    use reussir_syntax::source::FileId;
    use reussir_syntax::{Interner, SharedInterner};

    use super::*;
    use crate::semi::ctxt::Record;
    use crate::semi::hir::build::parse_raw;
    use crate::semi::hir::interface::{Interface, write};
    use crate::semi::hir::print::Printer;
    use crate::semi::hir::{Function, raw};
    use crate::semi::ty::{DefId, TyCtxt, TyKind};
    use crate::semi::{PackageFile, elaborate_package};
    use crate::{surface, with_tcx};

    impl<'tcx> Elaborator<'_, 'tcx> {
        fn extern_items(&self, kind: DefKind) -> Vec<DefId> {
            let defs = &self.externs.as_ref().expect("a loaded package").defs;
            let packages = 0..defs.packages.len();
            let rows = packages.flat_map(|package| {
                let rows = 0..defs.packages[package].interface.count(kind);
                rows.map(move |row| (package, row))
            });
            rows.map(|(package, row)| defs.at(package, kind, row).expect("a correct row"))
                .collect()
        }

        /// The functions of the loaded packages in the order of the interfaces.
        pub(in crate::semi) fn extern_functions(&self) -> Vec<&Function<'tcx>> {
            let externs = self.externs.as_deref().expect("a loaded package");
            let functions = self.extern_items(DefKind::Function).into_iter();
            let functions = functions.map(|def| externs.function(def).expect("no error"));
            functions
                .map(|f| &f.expect("a function").function)
                .collect()
        }

        fn extern_records(&self) -> Vec<&Record<'tcx>> {
            let records = self.extern_items(DefKind::Record).into_iter();
            records.map(|def| &self.records[&def]).collect()
        }
    }

    /// Elaborate `src` as a package, print its HIR, and parse it again — the same
    /// round trip `--extern` performs. (The reduction and header gating are the
    /// driver's business.)
    fn package_interface(
        tcx: &TyCtxt<'_>,
        package: &str,
        module: &[&str],
        src: &str,
    ) -> raw::Program {
        let interner = Arc::new(reussir_syntax::new_threaded_interner());
        let mut keys = interner.clone();
        let mut path = vec![keys.get_or_intern(package)];
        path.extend(module.iter().map(|s| keys.get_or_intern(s)));
        let parse = reussir_syntax::parse_with_interner(src, interner.clone());
        assert!(parse.ok(), "dep parse errors: {:#?}", parse.errors);
        let prog = surface::program(&parse.root);
        let files = [PackageFile {
            file: FileId::ROOT,
            module: path,
            program: &prog,
        }];
        let elab = elaborate_package(tcx, &files, &interner);
        assert!(!elab.has_errors(), "dep elab errors: {:#?}", elab.reports);
        let strings = elab.strings.entries();
        let bounds = elab.bound_names();
        let (traits, impls) =
            crate::semi::hir::trait_texts(&elab.traits, &elab.defs, elab.resolver);
        let lang = elab.lang.declared_by_def();
        let sources = reussir_syntax::source::SourceCache::single("<interface source>", src);
        let text = Printer::with_sources(&elab.defs, elab.resolver, &sources)
            .with_bounds(&bounds)
            .with_traits(&traits, &impls)
            .with_lang(&lang)
            .program(&elab.elaborated, &strings, &elab.records, &elab.trampolines);
        parse_raw(&text).expect("re-parse")
    }

    /// Declare `dep_src`'s printed interface, then elaborate `app_files`
    /// (module path, source) as a package rooted at `app` against it. This occurs
    /// with the text form, which makes all items, and with the binary form.
    fn check_with_dep(
        dep_src: &str,
        app_files: &[(&[&str], &str)],
        f: impl for<'a, 'tcx> Fn(&Elaborator<'a, 'tcx>),
    ) {
        let check = |is_binary: bool| {
            with_tcx(|tcx| {
                let program = package_interface(tcx, "dep", &[], dep_src);
                let file = write(&program).expect("complete tables");
                let interface = match is_binary {
                    true => Loaded::from_binary(None, &file),
                    false => Loaded::from_program(program),
                };
                let interface = interface.expect("load");
                let interner = Arc::new(reussir_syntax::new_threaded_interner());
                let mut keys = interner.clone();
                let app = keys.get_or_intern("app");
                let parses: Vec<_> = app_files
                    .iter()
                    .map(|(_, src)| {
                        let p = reussir_syntax::parse_with_interner(src, interner.clone());
                        assert!(p.ok(), "app parse errors for {src:?}: {:#?}", p.errors);
                        p
                    })
                    .collect();
                let programs: Vec<surface::Program> =
                    parses.iter().map(|p| surface::program(&p.root)).collect();
                let files: Vec<PackageFile> = app_files
                    .iter()
                    .zip(&programs)
                    .enumerate()
                    .map(|(i, ((module, _), program))| {
                        let mut path = vec![app];
                        path.extend(module.iter().map(|seg| keys.get_or_intern(seg)));
                        PackageFile {
                            file: FileId::from_index(i as u32),
                            module: path,
                            program,
                        }
                    })
                    .collect();
                let mut elab = Elaborator::new(tcx, &interner);
                elab.declare_extern_packages(&[ExternPackage {
                    name: "dep",
                    interface: &interface,
                    files: &[],
                }]);
                elab.run_package(&files);
                f(&elab);
            });
        };
        check(false);
        check(true);
    }

    /// The text form makes all items in the order of the file, and the binary form
    /// makes them in the order of the uses.
    #[test]
    fn a_printed_program_does_not_depend_on_the_order_of_the_requests() {
        let texts = RefCell::new(Vec::new());
        check_with_dep(
            "pub trait A { fn a<T>(self: Self, x: T) -> T; }\n\
             pub trait B<U> { fn b(self: Self, x: U) -> U; }\n\
             pub struct P<T> { pub x: T }\n\
             impl<T : Num> A for P<T> { fn a<V>(self: Self, x: V) -> V { x } }\n\
             impl<T : Num, U : Sync> B<U> for P<T> { fn b(self: Self, x: U) -> U { x } }",
            &[(
                &[],
                "pub trait Own<T> { fn own(self: Self) -> T; }\n\
                 pub fn second<T : dep::A>(x: T) -> i64 { x.a(1) }\n\
                 pub fn first(p: dep::P<i64>) -> i64 { p.a(1) }",
            )],
            |elab| {
                assert!(!elab.has_errors(), "{:#?}", elab.reports);
                let (traits, impls) =
                    crate::semi::hir::trait_texts(&elab.traits, &elab.defs, elab.resolver);
                let bounds = elab.bound_names();
                let text = Printer::new(&elab.defs, elab.resolver)
                    .with_bounds(&bounds)
                    .with_traits(&traits, &impls)
                    .program(&elab.elaborated, &[], &elab.records, &[]);
                assert!(text.contains("trait #dep::A<$0 (Self)>"), "{text}");
                texts.borrow_mut().push(text);
            },
        );
        let texts = texts.into_inner();
        assert_eq!(texts[0], texts[1]);
    }

    /// `#[lang]` markers travel through the interface: the consumer's
    /// registry binds the dependency's declaration, locations included.
    #[test]
    fn lang_items_reload_from_interfaces() {
        use crate::semi::lang::LangItem;
        check_with_dep(
            r#"#[lang("partial_eq")] pub trait PartialEq { fn eq(self: Self, other: Self) -> bool; }"#,
            &[(&[], "pub fn nop() -> i64 { 0 }")],
            |elab| {
                assert!(!elab.has_errors(), "{:#?}", elab.reports);
                let def = elab.lang.get(LangItem::PartialEq).expect("reloaded");
                assert_eq!(elab.sym(elab.defs.path(def).name()), "PartialEq");
                assert!(elab.lang_item_site(LangItem::PartialEq).is_some());
            },
        );
    }

    #[test]
    fn tensor_anchor_reloads_its_site_and_resolves_imported_builtin() {
        use crate::semi::lang::{FormerItem, LangItem};
        with_tcx(|tcx| {
            let program = package_interface(
                tcx,
                "core",
                &["intrinsic", "tensor"],
                include_str!("../../../../library/core/src/intrinsic/tensor.rr"),
            );
            let interface = Loaded::from_program(program).expect("load");
            let interner = Arc::new(reussir_syntax::new_threaded_interner());
            let mut keys = interner.clone();
            let app = keys.get_or_intern("app");
            let parse = reussir_syntax::parse_with_interner(
                "import core::intrinsic::tensor::Tensor as Tile; \
                 import core::intrinsic::tensor::Future as Pending; \
                 import core::intrinsic::tensor::Token as Ordered; \
                 pub fn async_types() { let f: Pending<Tile<f32>, Tile<[i32; ?, 0]>> = core::intrinsic::panic::panic(); let t: Ordered = core::intrinsic::panic::panic(); } \
                 import core::intrinsic::tensor::dynamic_slice as slice_tensor; \
                 import core::intrinsic::tensor::async_done as finish_tensor; \
                 #[kernel] pub fn sliced(x: Tile<[f32; 8]>, i: i32) -> Tile<[f32; 2]> { finish_tensor(async { slice_tensor<Tile<[f32; 2]>>(x, (i,)) }) } \
                 pub fn scalar() { let x: Tile<f32> = core::intrinsic::panic::panic(); } \
                 pub fn shaped() { let x: Tile<[f32; 0, ?]> = core::intrinsic::panic::panic(); }",
                interner.clone(),
            );
            assert!(parse.ok(), "{:#?}", parse.errors);
            let program = surface::program(&parse.root);
            let mut elab = Elaborator::new(tcx, &interner);
            let source_file = FileId::from_index(7);
            let files = [source_file];
            elab.declare_extern_packages(&[ExternPackage {
                name: "core",
                interface: &interface,
                files: &files,
            }]);
            elab.run_package(&[PackageFile {
                file: FileId::ROOT,
                module: vec![app],
                program: &program,
            }]);
            assert!(!elab.has_errors(), "{:#?}", elab.reports);
            for former in [FormerItem::TensorFuture, FormerItem::TensorToken] {
                let item = LangItem::Former(former);
                let def = elab.lang.get(item).expect("async anchor reloaded");
                assert!(elab.lang.is_former_anchor(def));
                let (file, span) = elab.lang_item_site(item).unwrap();
                assert_eq!(file, source_file);
                assert!(span.is_some());
            }
            let item = LangItem::Former(FormerItem::Tensor);
            let def = elab.lang.get(item).expect("Tensor anchor reloaded");
            assert!(elab.lang.is_former_anchor(def));
            let path: Vec<_> = elab.defs.path(def).0.iter().map(|&k| elab.sym(k)).collect();
            assert_eq!(path, ["core", "intrinsic", "tensor", "Tensor"]);
            let (file, span) = elab.lang_item_site(item).expect("Tensor declaration site");
            assert_eq!(file, source_file);
            assert!(
                span.is_some(),
                "Tensor's source span survives interface reload"
            );
            let text = Printer::new(&elab.defs, elab.resolver).program(
                &elab.elaborated,
                &elab.strings.entries(),
                &elab.records,
                &elab.trampolines,
            );
            assert!(
                text.contains(": Future<Tensor<f32>, Tensor<[i32; ?, 0]>>"),
                "{text}"
            );
            assert!(text.contains(": Token"), "{text}");
            assert!(text.contains(": Tensor<f32>"), "{text}");
            assert!(text.contains(": Tensor<[f32; 0, ?]>"), "{text}");
            assert!(
                !text.contains(": #core::intrinsic::tensor::Tensor"),
                "{text}"
            );
        });
    }

    #[test]
    fn device_former_anchors_reload_with_source_sites() {
        use crate::semi::lang::{FormerItem, LangItem};
        with_tcx(|tcx| {
            let program = package_interface(
                tcx,
                "core",
                &["intrinsic", "pjrt"],
                include_str!("../../../../library/core/src/intrinsic/pjrt.rr"),
            );
            let interface = Loaded::from_program(program).expect("load");
            let interner = Arc::new(reussir_syntax::new_threaded_interner());
            let mut keys = interner.clone();
            let mut elab = Elaborator::new(tcx, &interner);
            let mapped_file = FileId::from_index(17);
            let files = [mapped_file];
            elab.declare_extern_packages(&[ExternPackage {
                name: "core",
                interface: &interface,
                files: &files,
            }]);
            for former in [FormerItem::DevArray, FormerItem::DefaultPlacement] {
                let item = LangItem::Former(former);
                let def = elab.lang.get(item).expect("reloaded anchor");
                assert!(elab.lang.is_former_anchor(def));
                assert_eq!(elab.records[&def].ty_params.len(), former.arity());
                let (file, span) = elab.lang_item_site(item).expect("declaration site");
                assert_eq!(file, mapped_file);
                assert!(span.is_some());
            }
            let launch_item = LangItem::Intrinsic(crate::semi::lang::IntrinsicItem::PjrtLaunch);
            let launch_def = elab.lang.get(launch_item).expect("reloaded launch anchor");
            assert!(elab.lang.is_intrinsic_def(launch_def));
            assert_eq!(elab.lang_item_site(launch_item).unwrap().0, mapped_file);
            let source = "import core::intrinsic::pjrt::DevArray as Device; import core::intrinsic::pjrt::DefaultPlacement as Placement; pub fn f(x: Device<f32, Placement>) -> DevArray<f32> { x }";
            let parse = reussir_syntax::parse_with_interner(source, interner.clone());
            assert!(parse.ok(), "{:#?}", parse.errors);
            let program = surface::program(&parse.root);
            elab.run_package(&[PackageFile {
                file: FileId::ROOT,
                module: vec![keys.get_or_intern("app")],
                program: &program,
            }]);
            assert!(!elab.has_errors(), "{:#?}", elab.reports);
            assert!(
                matches!(elab.elaborated[0].return_ty.kind(), TyKind::DevArray { placement, .. } if matches!(placement.kind(), TyKind::DefaultPlacement))
            );
        });
    }

    const TRAIT_DEP: &str = "pub trait Show { fn show(self: Self) -> i64; }\n\
         pub struct P { pub x: i64 }\n\
         impl Show for P { fn show(self: Self) -> i64 { self.x } }\n\
         pub fn use_show<T: Show>(x: T) -> i64 { x.show() }";

    /// Trait items reload across the interface: an extern trait dispatches
    /// on its extern type (dot and path form), bounds name it, and the
    /// dependency's own bounded generic accepts the extern type again.
    #[test]
    fn extern_traits_dispatch_across_packages() {
        check_with_dep(
            TRAIT_DEP,
            &[(
                &[],
                "pub fn direct(p: dep::P) -> i64 { p.show() }\n\
                 pub fn path_call(p: dep::P) -> i64 { dep::Show::show(p) }\n\
                 pub fn bounded<T: dep::Show>(x: T) -> i64 { x.show() }\n\
                 pub fn call_dep(p: dep::P) -> i64 { dep::use_show(p) }",
            )],
            |elab| {
                assert!(!elab.has_errors(), "{:#?}", elab.reports);
            },
        );
    }

    /// A consumer impl of an extern trait for a local type joins the same
    /// coherence world as the loaded impls: it is accepted, dispatches, and
    /// a both-extern impl or a duplicate is rejected by the same gates.
    #[test]
    fn consumer_impls_of_extern_traits_join_coherence() {
        check_with_dep(
            TRAIT_DEP,
            &[(
                &[],
                "pub struct Q { pub y: i64 }\n\
                 impl dep::Show for Q { fn show(self: Self) -> i64 { self.y } }\n\
                 pub fn go(q: Q) -> i64 { q.show() }",
            )],
            |elab| {
                assert!(!elab.has_errors(), "{:#?}", elab.reports);
            },
        );
        // A local trait for an extern type is accepted too.
        check_with_dep(
            TRAIT_DEP,
            &[(
                &[],
                "pub trait Local { fn l(self: Self) -> i64; }\n\
                 impl Local for dep::P { fn l(self: Self) -> i64 { self.x } }\n\
                 pub fn go(p: dep::P) -> i64 { p.l() }",
            )],
            |elab| assert!(!elab.has_errors(), "{:#?}", elab.reports),
        );
        // Both trait and head extern: the orphan rule refuses.
        check_with_dep(
            TRAIT_DEP,
            &[(
                &[],
                "impl dep::Show for dep::P { fn show(self: Self) -> i64 { 9 } }",
            )],
            |elab| {
                assert!(
                    elab.reports.iter().any(|r| r
                        .message
                        .contains("the trait or the self type's head must be local")),
                    "{:#?}",
                    elab.reports
                );
            },
        );
        // A consumer impl overlapping a loaded one: coherence refuses.
        check_with_dep(
            TRAIT_DEP,
            &[
                (
                    &[],
                    "pub struct Q { pub y: i64 }\n\
                 impl dep::Show for Q { fn show(self: Self) -> i64 { 1 } }\n\
                 mod b;",
                ),
                (
                    &["b"],
                    "impl dep::Show for super::Q { fn show(self: Self) -> i64 { 2 } }",
                ),
            ],
            |elab| {
                assert!(
                    elab.reports
                        .iter()
                        .any(|r| r.message.contains("conflicting implementations of trait")),
                    "{:#?}",
                    elab.reports
                );
            },
        );
    }

    const DEP: &str = "pub struct Point { pub x: i64, pub y: i64 }\n\
                       impl Point {\n\
                           pub fn norm(self: Self) -> i64 { self.x + self.y }\n\
                           fn secret(self: Self) -> i64 { self.x }\n\
                       }\n\
                       pub struct Mixed { pub a: i64, b: i64 }\n\
                       struct Hidden { v: i64 }\n\
                       fn private_helper(h: Hidden) -> i64 { h.v }\n\
                       pub fn api<T : Num>(x: T) -> T { private_helper(Hidden { v: 1 }); x }\n\
                       pub fn narrow<T : Integral>(x: T) -> T { x }\n\
                       pub fn both<T : Num + Sync>(x: T) -> T { x }\n\
                       pub struct Holder<T : Num> { pub v: T }\n\
                       pub fn ground(x: i64) -> i64 { x + 1 }\n\
                       pub enum Opt { None, Some(i64) }";

    #[test]
    fn extern_method_dot_call_resolves() {
        check_with_dep(
            DEP,
            &[(
                &[],
                "fn a(p: dep::Point) -> i64 { p.norm() }\n\
                 fn b(p: dep::Point) -> i64 { dep::Point::norm(p) }",
            )],
            |elab| {
                assert!(!elab.has_errors(), "{:#?}", elab.reports);
            },
        );
    }

    /// The dot fallback's absolute lookup bypasses `resolve_extern`'s pub
    /// gate; the method path must re-apply it, keeping the is-private wording
    /// distinct from not-found.
    #[test]
    fn extern_private_method_gated_on_dot_call() {
        check_with_dep(
            DEP,
            &[(
                &[],
                "fn a(p: dep::Point) -> i64 { p.secret() }\n\
                 fn b(p: dep::Point) -> i64 { p.nope() }",
            )],
            |elab| {
                let messages: Vec<&str> = elab.reports.iter().map(|r| r.message.as_str()).collect();
                assert!(
                    messages.contains(&"function `secret` in package `dep` is private"),
                    "{messages:#?}"
                );
                assert!(
                    messages
                        .iter()
                        .any(|m| m.contains("no field or method `nope`")),
                    "{messages:#?}"
                );
            },
        );
    }

    #[test]
    fn impl_of_extern_package_type_rejected() {
        check_with_dep(
            DEP,
            &[(
                &[],
                "impl dep::Point { pub fn flip(p: dep::Point) -> i64 { p.x } }",
            )],
            |elab| {
                assert!(
                    elab.reports.iter().any(|r| r.message.contains(
                        "cannot define methods for `dep::Point` from extern package `dep`"
                    )),
                    "{:#?}",
                    elab.reports
                );
            },
        );
    }

    #[test]
    fn extern_bounds_reload() {
        check_with_dep(
            DEP,
            &[(&[], "fn go(x: i64) -> i64 { dep::api(x) }")],
            |elab| {
                assert!(!elab.has_errors(), "elab errors: {:#?}", elab.reports);
                let api = elab
                    .extern_functions()
                    .into_iter()
                    .find(|f| elab.defs.path(f.def).display(elab.resolver) == "dep::api")
                    .expect("api carried");
                let (_, g) = api.generics[0];
                assert_eq!(
                    elab.generic_bounds(g),
                    [elab.lang.num],
                    "reloaded binder carries the serialized bound"
                );
            },
        );
    }

    /// A single-bound extern function checks at the consumer call site:
    /// the satisfied instantiation is clean, the violating one names the
    /// bound.
    #[test]
    fn extern_fn_bound_satisfied_and_violated() {
        check_with_dep(
            DEP,
            &[(&[], "fn ok(x: i64) -> i64 { dep::narrow(x) }")],
            |elab| assert!(!elab.has_errors(), "{:#?}", elab.reports),
        );
        check_with_dep(
            DEP,
            &[(&[], "fn bad(x: f64) -> f64 { dep::narrow(x) }")],
            |elab| {
                assert!(
                    elab.reports.iter().any(|r| r.message.contains("Integral")),
                    "{:#?}",
                    elab.reports
                );
            },
        );
    }

    /// A multi-bound binder reloads with every TraitId, in order.
    #[test]
    fn extern_multi_bound_reloads_whole() {
        check_with_dep(
            DEP,
            &[(&[], "fn ok(x: i64) -> i64 { dep::both(x) }")],
            |elab| {
                assert!(!elab.has_errors(), "{:#?}", elab.reports);
                let both = elab
                    .extern_functions()
                    .into_iter()
                    .find(|f| elab.defs.path(f.def).display(elab.resolver) == "dep::both")
                    .expect("both carried");
                let (_, g) = both.generics[0];
                assert_eq!(
                    elab.generic_bounds(g),
                    [elab.lang.num, elab.lang.sync],
                    "both bounds reload, in declaration order"
                );
            },
        );
    }

    /// A bounded extern *record* checks its bound where the consumer
    /// instantiates it — construction included.
    #[test]
    fn extern_record_bound_checks_at_construction() {
        check_with_dep(
            DEP,
            &[(&[], "fn ok() -> i64 { dep::Holder { v: 2 }.v }")],
            |elab| assert!(!elab.has_errors(), "{:#?}", elab.reports),
        );
        check_with_dep(
            DEP,
            &[(&[], "fn bad() -> bool { dep::Holder { v: true }.v }")],
            |elab| {
                assert!(
                    elab.reports.iter().any(|r| r.message.contains("Num")),
                    "{:#?}",
                    elab.reports
                );
            },
        );
    }

    #[test]
    fn extern_bound_violation_reports_at_consumer_call_site() {
        check_with_dep(
            DEP,
            &[(&[], "fn bad(p: dep::Point) -> dep::Point { dep::api(p) }")],
            |elab| {
                assert!(
                    elab.reports.iter().any(|r| r.message.contains("Num")),
                    "expected a Num-bound violation at the consumer call: {:#?}",
                    elab.reports
                );
            },
        );
    }

    #[test]
    fn extern_unknown_bound_reports() {
        with_tcx(|tcx| {
            let text = "pub fn #dep::odd<$0 (T): NotATrait>(v0 (x): $0) -> $0 {\n    v0 : $0\n}\n";
            let interface = Loaded::from_text(text).expect("parse");
            let interner = Arc::new(reussir_syntax::new_threaded_interner());
            let mut elab = Elaborator::new(tcx, &interner);
            elab.declare_extern_packages(&[ExternPackage {
                name: "dep",
                interface: &interface,
                files: &[],
            }]);
            assert!(
                elab.reports
                    .iter()
                    .any(|r| r.message.contains("unknown trait bound `NotATrait`")),
                "{:#?}",
                elab.reports
            );
            // Declaration completes: the binder degrades to the resolvable
            // subset instead of aborting the load.
            assert_eq!(elab.extern_functions().len(), 1);
        });
    }

    /// Without the error, the consumer would use an empty layout for `Square`.
    #[test]
    fn an_item_that_its_package_does_not_have_reports() {
        with_tcx(|tcx| {
            let write = |text| write(&parse_raw(text).expect("parse")).expect("complete tables");
            let shape = write("pub [shared] struct #shape::Circle { \"radius\": i64 };");
            let geom = write(
                "pub [shared] struct #geom::Holder { \"c\": #shape::Circle, \"s\": #shape::Square };",
            );
            let load = |file, is_binary| match is_binary {
                true => Loaded::from_binary(None, file),
                false => Loaded::from_program(Interface::new(file).unwrap().program().unwrap()),
            };
            for is_binary in [false, true] {
                let shape = load(&shape, is_binary).expect("load");
                let geom = load(&geom, is_binary).expect("load");
                let interner = Arc::new(reussir_syntax::new_threaded_interner());
                let mut elab = Elaborator::new(tcx, &interner);
                let package = |name, interface| ExternPackage {
                    name,
                    interface,
                    files: &[],
                };
                elab.declare_extern_packages(&[package("geom", &geom), package("shape", &shape)]);
                assert_eq!(elab.reports.is_empty(), is_binary, "{:#?}", elab.reports);
                let path = ["geom", "Holder"].map(|name| interner.intern(name));
                let holder = elab.defs.lookup_record(&path).expect("in the interface");
                assert!(elab.records.get(&holder).is_some());
                elab.report_extern_errors();
                let messages: Vec<_> = elab.reports.iter().map(|r| r.message.as_str()).collect();
                assert_eq!(
                    messages,
                    [
                        "cannot read `geom::Holder` from the interface of its package: \
                         cannot find `shape::Square`; \
                         the interfaces of `geom` and `shape` do not match"
                    ]
                );
            }
        });
    }

    #[test]
    fn an_item_of_a_different_package_reports() {
        with_tcx(|tcx| {
            let geom = Loaded::from_text("pub trait #shape::Show<$0 (Self)> { }").expect("parse");
            let interner = Arc::new(reussir_syntax::new_threaded_interner());
            let mut elab = Elaborator::new(tcx, &interner);
            elab.declare_extern_packages(&[ExternPackage {
                name: "geom",
                interface: &geom,
                files: &[],
            }]);
            let messages: Vec<_> = elab.reports.iter().map(|r| r.message.as_str()).collect();
            let error = "cannot read the interface of `geom`: \
                         `shape::Show` is not an item of this package";
            assert_eq!(messages, [error]);
        });
    }

    /// A text interface makes all bodies when it loads, and a binary interface
    /// makes a body at its first use.
    #[test]
    fn a_body_that_names_a_missing_item_reports() {
        with_tcx(|tcx| {
            let text = "pub fn #dep::good<$0 (T)>(v0 (x): $0) -> $0 {\n    v0 : $0\n}\n\
                        pub fn #dep::bad<$0 (T)>(v0 (x): $0) -> $0 {\n    \
                        #dep::gone::<$0>(v0 : $0) : $0\n}\n";
            let raw = crate::semi::hir::build::parse_raw(text).expect("parse");
            let file = crate::semi::hir::interface::write(&raw).expect("complete tables");
            let interner = Arc::new(reussir_syntax::new_threaded_interner());
            let error = "cannot read `dep::bad` from the interface of its package: \
                         cannot find `dep::gone`";
            let check = |is_binary: bool, reports: &[&str]| {
                let interface = match is_binary {
                    true => Loaded::from_binary(None, &file),
                    false => Loaded::from_text(text),
                };
                let interface = interface.expect("load");
                let mut elab = Elaborator::new(tcx, &interner);
                let package = ExternPackage {
                    name: "dep",
                    interface: &interface,
                    files: &[],
                };
                elab.declare_extern_packages(&[package]);
                let messages: Vec<_> = elab.reports.iter().map(|r| r.message.as_str()).collect();
                assert_eq!(messages, reports);
                let find = |name| {
                    let path = ["dep", name].map(|segment| interner.intern(segment));
                    elab.defs.lookup_function(&path).expect("declared")
                };
                let externs = elab.externs.as_ref().expect("a loaded package");
                assert_eq!(externs.function(find("bad")).err().as_deref(), Some(error));
                let good = externs
                    .function(find("good"))
                    .expect("no error")
                    .expect("a function");
                assert!(good.function.body.is_some());
            };
            check(false, &[error]);
            check(true, &[]);
        });
    }

    #[test]
    fn extern_boundless_dump_still_loads() {
        with_tcx(|tcx| {
            let text = "pub fn #dep::id<$0 (T)>(v0 (x): $0) -> $0 {\n    v0 : $0\n}\n";
            let interface = Loaded::from_text(text).expect("parse");
            let interner = Arc::new(reussir_syntax::new_threaded_interner());
            let mut elab = Elaborator::new(tcx, &interner);
            elab.declare_extern_packages(&[ExternPackage {
                name: "dep",
                interface: &interface,
                files: &[],
            }]);
            assert!(elab.reports.is_empty(), "{:#?}", elab.reports);
            let id = elab.extern_functions()[0];
            let (_, g) = id.generics[0];
            assert!(elab.generic_bounds(g).is_empty());
        });
    }

    #[test]
    fn pub_items_resolve_through_the_package_head() {
        check_with_dep(
            DEP,
            &[(
                &[],
                "fn go(x: i64) -> i64 {\n\
                     let p = dep::Point { x: dep::api(x), y: dep::ground(x) };\n\
                     p.x + p.y\n\
                 }\n\
                 fn pick(x: i64) -> i64 {\n\
                     let o = dep::Opt::Some(x);\n\
                     match o {\n\
                         dep::Opt::Some(v) => v,\n\
                         dep::Opt::None => 0\n\
                     }\n\
                 }",
            )],
            |elab| {
                assert!(!elab.has_errors(), "elab errors: {:#?}", elab.reports);
                // The extern bodies are carried (remapped) for later
                // monomorphization, outside the consumer's own item list.
                let api = elab
                    .extern_functions()
                    .into_iter()
                    .find(|f| elab.defs.path(f.def).display(elab.resolver) == "dep::api")
                    .expect("api carried");
                assert!(api.body.is_some(), "generic body ships and is carried");
                assert_eq!(elab.elaborated.len(), 2, "consumer items only");
                assert!(
                    elab.records.values().next().is_none(),
                    "consumer records only"
                );
                // Field visibility survives the `.rri` round trip and remap.
                let point = elab
                    .extern_records()
                    .into_iter()
                    .find(|r| elab.sym(r.name) == "dep::Point")
                    .expect("extern Point carried");
                let crate::semi::ctxt::RecordFields::Named(fs) =
                    point.fields.as_ref().expect("populated")
                else {
                    panic!("named fields");
                };
                assert!(
                    fs.iter()
                        .all(|&(_, _, _, v)| v == crate::surface::Visibility::Public),
                    "{fs:#?}"
                );
            },
        );
    }

    #[test]
    fn private_extern_fields_are_rejected_distinctly() {
        check_with_dep(
            DEP,
            &[(
                &[],
                "fn a(m: dep::Mixed) -> i64 { m.a }\n\
                 fn b(m: dep::Mixed) -> i64 { m.b }\n\
                 fn c() -> dep::Mixed { dep::Mixed { a: 1, b: 2 } }\n\
                 fn d(m: dep::Mixed) -> i64 { m.nope }",
            )],
            |elab| {
                let messages: Vec<&str> = elab.reports.iter().map(|r| r.message.as_str()).collect();
                // The pub field elaborates; the private one is access
                // control, not absence — one level below the item-level
                // is-private/not-found split.
                assert!(
                    messages.contains(&"field `b` of record `dep::Mixed` is private"),
                    "{messages:#?}"
                );
                assert!(
                    messages.contains(
                        &"cannot construct `dep::Mixed` outside its module: \
                          field(s) `b` are private"
                    ),
                    "{messages:#?}"
                );
                assert!(messages.contains(&"no such field"), "{messages:#?}");
                assert_eq!(messages.len(), 3, "{messages:#?}");
            },
        );
    }

    #[test]
    fn private_extern_items_are_rejected_distinctly() {
        check_with_dep(
            DEP,
            &[(
                &[],
                "fn a(x: i64) -> i64 { dep::private_helper(x) }\n\
                 fn b(x: i64) -> i64 { dep::nope(x) }\n\
                 fn c(h: dep::Hidden) -> i64 { 0 }\n\
                 fn d() -> i64 { dep::Hidden { v: 1 }; 0 }",
            )],
            |elab| {
                let messages: Vec<&str> = elab.reports.iter().map(|r| r.message.as_str()).collect();
                // A private hit is access control, not absence …
                assert!(
                    messages.contains(&"function `private_helper` in package `dep` is private"),
                    "{messages:#?}"
                );
                assert!(
                    messages
                        .iter()
                        .filter(|m| m.contains("record `Hidden` in package `dep` is private"))
                        .count()
                        == 2,
                    "type and constructor positions both gate: {messages:#?}"
                );
                // … and absence stays not-found.
                assert!(
                    messages
                        .iter()
                        .any(|m| m.contains("unknown function `dep::nope`")),
                    "{messages:#?}"
                );
                assert!(
                    !messages
                        .iter()
                        .any(|m| m.contains("unknown function `dep::private_helper`")),
                    "private must not double-report as unknown: {messages:#?}"
                );
            },
        );
    }

    #[test]
    fn extern_head_and_local_modules_never_shadow() {
        // A local module named like the extern: `dep::…` resolves in the
        // extern package only (miss, not the local module), while the local
        // module stays reachable through `root::`.
        check_with_dep(
            DEP,
            &[
                (
                    &[],
                    "fn go(x: i64) -> i64 { dep::local(x) }\n\
                     fn ok(x: i64) -> i64 { root::dep::local(x) }",
                ),
                (&["dep"], "pub fn local(x: i64) -> i64 { x }"),
            ],
            |elab| {
                let messages: Vec<&str> = elab.reports.iter().map(|r| r.message.as_str()).collect();
                assert!(
                    messages
                        .iter()
                        .any(|m| m.contains("unknown function `dep::local`")),
                    "the extern head owns the path: {messages:#?}"
                );
                assert!(
                    !messages.iter().any(|m| m.contains("root::dep")),
                    "`root::` still reaches the local module: {messages:#?}"
                );
            },
        );
    }

    /// Declaring with a file map rewrites every imported item's `file` —
    /// functions (with and without bodies), prototypes, records, ffi imports
    /// and their preludes — into the consumer's cache id space; spans stay
    /// (byte offsets into the same content). Without a map (text-dump
    /// targets), ids pass through untouched.
    #[test]
    fn extern_item_files_remap_into_the_consumer_cache() {
        use reussir_syntax::source::SourceCache;

        let dep_src = "extern \"rust\" [{ use reussir_rt::collections::vec::Vec as RVec; }];\n\
                       #[ffi(rust = \"::reussir_rt::collections::vec::Vec\")]\n\
                       pub struct Vec<T>;\n\
                       #[ffi(import)]\n\
                       pub fn new<T>() -> Vec<T> [{ RVec::new() }];\n\
                       pub struct Point { x: i64, y: i64 }\n\
                       fn helper(p: Point) -> i64 { p.x }\n\
                       pub fn api<T : Num>(x: T) -> T { helper(Point { x: 1, y: 2 }); x }\n\
                       pub fn ground(x: i64) -> i64 { x + 1 }";
        with_tcx(|tcx| {
            // Elaborate the dep and print it in sources form, so the parsed
            // interface carries a file table and per-item `in <id>` files.
            let interner = Arc::new(reussir_syntax::new_threaded_interner());
            let mut keys = interner.clone();
            let dep = keys.get_or_intern("dep");
            let parse = reussir_syntax::parse_with_interner(dep_src, interner.clone());
            assert!(parse.ok(), "dep parse errors: {:#?}", parse.errors);
            let prog = surface::program(&parse.root);
            let files = [PackageFile {
                file: FileId::ROOT,
                module: vec![dep],
                program: &prog,
            }];
            let elab = elaborate_package(tcx, &files, &interner);
            assert!(!elab.has_errors(), "dep elab errors: {:#?}", elab.reports);
            let cache = SourceCache::single("lib.rr", dep_src);
            let strings = elab.strings.entries();
            let (traits, impls) =
                crate::semi::hir::trait_texts(&elab.traits, &elab.defs, elab.resolver);
            let text = Printer::with_sources(&elab.defs, elab.resolver, &cache)
                .with_ffi_metadata(&elab.ffi_preludes, &elab.ffi_imports)
                .with_traits(&traits, &impls)
                .program(&elab.elaborated, &strings, &elab.records, &elab.trampolines);

            let with_declared = |files: &[FileId], check: &dyn Fn(&Elaborator)| {
                let interface = Loaded::from_text(&text).expect("re-parse");
                assert!(interface.files().eq(["lib.rr"]), "table travels");
                let interner = Arc::new(reussir_syntax::new_threaded_interner());
                let mut elab = Elaborator::new(tcx, &interner);
                elab.declare_extern_packages(&[ExternPackage {
                    name: "dep",
                    interface: &interface,
                    files,
                }]);
                check(&elab);
            };

            // The consumer's cache already holds its own files, so the dep's
            // single entry lands at some later id.
            let mapped = FileId::from_index(7);
            with_declared(&[mapped], &|consumer| {
                for func in consumer.extern_functions() {
                    assert_eq!(func.file, mapped, "function files remap");
                    assert!(func.span.is_some(), "spans survive the remap");
                }
                for record in consumer.extern_records() {
                    assert_eq!(record.file, mapped, "record files remap");
                }
                let externs = consumer.externs.as_ref().expect("a loaded package");
                let functions = consumer.extern_functions().into_iter();
                let imports: Vec<_> = functions
                    .filter_map(|f| externs.function(f.def).unwrap()?.ffi_import.as_ref())
                    .collect();
                assert!(!imports.is_empty(), "ffi import carried");
                for import in imports {
                    assert_eq!(import.file, mapped, "ffi import files remap");
                }
                assert!(!consumer.extern_ffi_preludes.is_empty(), "prelude carried");
                for prelude in &consumer.extern_ffi_preludes {
                    assert_eq!(prelude.file, mapped, "prelude files remap");
                }
            });

            with_declared(&[], &|without_map| {
                for func in without_map.extern_functions() {
                    assert_eq!(func.file, FileId::UNKNOWN);
                }
            });
        });
    }

    #[test]
    fn imports_cannot_bind_an_extern_head() {
        check_with_dep(
            DEP,
            &[(
                &[],
                "import core::intrinsic::math as dep;\nfn go() -> i64 { 0 }",
            )],
            |elab| {
                assert!(
                    elab.reports
                        .iter()
                        .any(|r| r.message.contains("`dep` is the name of a dependency")),
                    "{:#?}",
                    elab.reports
                );
            },
        );
    }
}
