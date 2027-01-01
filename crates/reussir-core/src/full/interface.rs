//! The package export closure: what `--emit rri` ships, computed over the
//! elaborated HIR. See *agentic-note*: design-rri.
//!
//! An `.rri` interface must let a foreign package type-check against this one
//! and monomorphize its generics locally. That fixes the contents exactly:
//!
//! - every `pub` **generic** ships with its full body (the foreign compilation
//!   re-instantiates it), and so does every generic those bodies transitively
//!   call, `pub` or not;
//! - the interface includes the bodies of inline functions and kernels.
//!   A consumer needs the kernel body to compile a launch.
//! - every other ground function the shipped surface mentions — `pub` grounds, and
//!   any ground a shipped body calls — ships as a bodyless **prototype**: its
//!   symbol stays externally linkable in this package's artifacts (the
//!   [`mono_exports`](super::mono::mono_exports) guarantee from the linkage
//!   side, which is *derived from this closure* so the two cannot drift);
//! - the interface includes all public records and records that other
//!   exported items use. Their fields determine the layout.
//! - **strings** shipped bodies reference travel with them.
//!
//! All of these are items of this package. An interface names an item of a
//! dependency by its path, and only the interface of the dependency has the
//! item, so a consumer must load all transitive dependencies.
//!
//! Trampolines (`#[main]`, `extern "C" trampoline`) never ship: they are this
//! package's own link surface and its monomorphization roots, not something a
//! consumer may re-instantiate.

use std::collections::VecDeque;
use std::convert::Infallible;
use std::ops::ControlFlow;

use rustc_hash::{FxHashMap, FxHashSet};

use crate::ir::{IrVisitable, IrVisitor};
use crate::semi::hir::Function;
use crate::semi::resolve::DefKind;
use crate::semi::traits::{ImplDef, ImplId, TraitDb, TraitDef, TraitId};
use crate::semi::ty::{DefId, GenericId, Ty, TyKind};
use crate::surface::Visibility;
use crate::utils::string::StringToken;

use super::mono::MonoInput;

/// Whether a trait belongs in an export closure at all: a trait of a
/// dependency does not, and compiler-provided declarations — the
/// construction-time builtins and the site-less comparison-tower fallback —
/// never ship; a consumer session re-registers them from the compiler
/// itself. A *declared* sealed trait (`core`'s numeric tower) ships like any
/// other.
fn exportable(input: &MonoInput<'_, '_>, t: &TraitDef<'_>) -> bool {
    input.declares(t.def) && !t.compiler_provided()
}

/// Whether the impl block is in this package. The orphan rule ties each impl to
/// the package of its trait or of its self type, and no dependency can name an
/// item of this package.
fn declares_impl(input: &MonoInput<'_, '_>, db: &TraitDb<'_, '_>, imp: &ImplDef<'_>) -> bool {
    !imp.compiler_provided()
        && (input.declares(db.trait_def(imp.trait_ref.trait_id).def)
            || matches!(*imp.self_ty.kind(), TyKind::Record { def, .. } if input.declares(def)))
}

/// The `.rri` format integer, bumped on any change to the textual grammar or
/// its meaning. The header's `producer` string (the exact producing rrc
/// version) gates the rest while the format is unstable.
pub const RRI_FORMAT: u32 = 1;

/// The defs and ancillary facts an `.rri` interface ships. All sets are over
/// the producing elaboration's ids; emission resolves them back through the
/// same tables it prints.
#[derive(Debug, Default)]
pub struct ExportClosure {
    /// The interface includes the bodies of generic functions, inline functions and kernels.
    pub bodies: FxHashSet<DefId>,
    /// Functions shipped as bodyless prototypes: `pub` ground functions, plus
    /// every ground function a shipped body calls. At load time a bodyless
    /// prototype means *external declaration* — the symbol resolves against
    /// this package's compiled artifacts.
    pub protos: FxHashSet<DefId>,
    /// Records shipped in full, closed over field types.
    pub records: FxHashSet<DefId>,
    /// String literals referenced by shipped bodies.
    pub strings: FxHashSet<StringToken>,
    /// Trait items shipped, by the trait's def: `pub` traits, every trait a
    /// shipped body's `TraitCall` or a shipped binder's bound names, and
    /// their super-traits.
    pub traits: FxHashSet<DefId>,
    /// Impls shipped: each impl of a shipped trait, and each impl of a
    /// dependency's trait (coherence wants consumers to see every impl of a
    /// trait they can name).
    pub impls: FxHashSet<ImplId>,
}

/// Whether a consumer compiles `func` from its body instead of referring to
/// this package's symbol.
pub(super) fn ships_body(func: &Function<'_>) -> bool {
    !func.generics.is_empty() || func.is_kernel || func.inline.is_some()
}

/// Compute the items of this package that a consumer needs.
pub fn export_closure(input: &MonoInput<'_, '_>) -> ExportClosure {
    let mut exports = Exports {
        input,
        functions: input.elaborated.iter().map(|f| (f.def, f)).collect(),
        closure: ExportClosure::default(),
        work: VecDeque::new(),
        types: FxHashSet::default(),
    };
    for function in input.elaborated {
        if function.visibility == Visibility::Public {
            exports.function(function.def);
        }
    }
    for (&def, record) in input.records.iter() {
        if record.visibility == Visibility::Public || input.lang.contains_key(&def) {
            exports.record(def);
        }
    }

    // Each local trait releases its impls when it enters the closure.
    // Consumers can already name the traits of dependencies.
    let mut impls = FxHashMap::<TraitId, Vec<_>>::default();
    if let Some(db) = input.traits.db {
        for t in db.traits() {
            if t.visibility == Visibility::Public {
                exports.trait_decl(t);
            }
        }
        for imp in db.impls().filter(|imp| declares_impl(input, db, imp)) {
            let id = imp.trait_ref.trait_id;
            if input.declares(db.trait_def(id).def) {
                impls.entry(id).or_default().push(imp);
            } else {
                exports.work.push_back(Item::Impl(imp));
            }
        }
    }

    while let Some(item) = exports.work.pop_front() {
        let result = match item {
            Item::Function(f) if ships_body(f) => f.visit_with(&mut exports),
            Item::Function(f) => (&f.params, f.return_ty).visit_with(&mut exports),
            Item::Record(def) => input.records.get(&def).visit_with(&mut exports),
            Item::Trait(t) => {
                if let Some(items) = impls.remove(&t.id) {
                    exports.work.extend(items.into_iter().map(Item::Impl));
                }
                t.visit_with(&mut exports)
            }
            Item::Impl(imp) => {
                exports.closure.impls.insert(imp.id);
                imp.visit_with(&mut exports)
            }
        };
        let ControlFlow::Continue(()) = result;
    }
    exports.closure
}

enum Item<'a, 'tcx> {
    Function(&'a Function<'tcx>),
    Record(DefId),
    Trait(&'a TraitDef<'tcx>),
    Impl(&'a ImplDef<'tcx>),
}

struct Exports<'s, 'a, 'tcx> {
    input: &'s MonoInput<'a, 'tcx>,
    functions: FxHashMap<DefId, &'a Function<'tcx>>,
    closure: ExportClosure,
    work: VecDeque<Item<'a, 'tcx>>,
    types: FxHashSet<Ty<'tcx>>,
}

impl<'a, 'tcx> Exports<'_, 'a, 'tcx> {
    fn function(&mut self, def: DefId) {
        let Some(&f) = self.functions.get(&def) else {
            return;
        };
        let set = if ships_body(f) {
            &mut self.closure.bodies
        } else {
            &mut self.closure.protos
        };
        if set.insert(def) {
            self.work.push_back(Item::Function(f));
        }
    }

    fn record(&mut self, def: DefId) {
        if self.closure.records.insert(def) {
            self.work.push_back(Item::Record(def));
        }
    }

    fn trait_decl(&mut self, t: &'a TraitDef<'tcx>) {
        if exportable(self.input, t) && self.closure.traits.insert(t.def) {
            self.work.push_back(Item::Trait(t));
        }
    }

    fn reference(&mut self, def: DefId) {
        if !self.input.declares(def) {
            return;
        }
        match self.input.defs.info(def).kind {
            DefKind::Function => self.function(def),
            DefKind::Record => self.record(def),
            DefKind::Trait => {
                if let Some(db) = self.input.traits.db
                    && let Some(id) = db.trait_by_def(def)
                {
                    self.trait_decl(db.trait_def(id));
                }
            }
        }
    }
}

impl<'ir, 'tcx: 'ir> IrVisitor<'ir, 'tcx> for Exports<'_, '_, 'tcx> {
    type Break = Infallible;

    fn visit_ty(&mut self, ty: Ty<'tcx>) -> ControlFlow<Self::Break> {
        if self.types.insert(ty) {
            ty.walk(&mut |t| match *t.kind() {
                TyKind::Record { def, .. } | TyKind::Assoc { trait_def: def, .. } => {
                    self.reference(def)
                }
                _ => {}
            });
        }
        ControlFlow::Continue(())
    }

    fn visit_generic(&mut self, id: GenericId) -> ControlFlow<Self::Break> {
        let traits = self.input.traits;
        if let (Some(db), Some(env)) = (traits.db, traits.env) {
            for &bound in db.generic_bounds(env, id) {
                self.trait_decl(db.trait_def(bound));
            }
        }
        ControlFlow::Continue(())
    }

    fn visit_trait_id(&mut self, id: TraitId) -> ControlFlow<Self::Break> {
        if let Some(db) = self.input.traits.db {
            self.trait_decl(db.trait_def(id));
        }
        ControlFlow::Continue(())
    }

    fn visit_string(&mut self, token: StringToken) -> ControlFlow<Self::Break> {
        self.closure.strings.insert(token);
        ControlFlow::Continue(())
    }

    fn visit_def(&mut self, def: DefId) -> ControlFlow<Self::Break> {
        self.reference(def);
        ControlFlow::Continue(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::semi::elaborate;
    use crate::{surface, with_tcx};

    #[test]
    fn comparison_impls_stay_in_the_compiler() {
        let source = r#"
            #[lang("partial_eq")] pub trait PartialEq {}
            #[lang("eq")] pub trait Eq: PartialEq {}
            #[lang("partial_ord")] pub trait PartialOrd: PartialEq {}
            #[lang("ord")] pub trait Ord: Eq + PartialOrd {}
        "#;
        with_tcx(|tcx| {
            let interner = std::sync::Arc::new(reussir_syntax::new_threaded_interner());
            let parse = reussir_syntax::parse_with_interner(source, interner.clone());
            assert!(parse.ok(), "{:#?}", parse.errors);
            let prog = surface::program(&parse.root);
            let elab = elaborate(tcx, &prog, &interner);
            assert!(!elab.has_errors(), "{:#?}", elab.reports);
            let input = elab.mono_input();
            let db = input.traits.db.unwrap();
            let closure = export_closure(&input);
            assert!(db.impls().any(|imp| {
                imp.compiler_provided()
                    && closure
                        .traits
                        .contains(&db.trait_def(imp.trait_ref.trait_id).def)
            }));
            assert!(closure.impls.is_empty());
        });
    }

    #[test]
    fn export_follows_bounds_on_records_methods_and_impls() {
        let source = "
            trait RecordBound {}
            trait MethodBound {}
            trait ImplBound {}
            trait Base {}
            trait Hidden: Base {}
            pub struct Holder<T: RecordBound> { pub x: T }
            pub struct Wrap<T> { pub x: T }
            pub trait Api { fn apply<T: MethodBound>(self: Self, x: T) -> T; }
            pub trait Marker {}
            impl<T: ImplBound> Marker for Wrap<T> {}
            impl<T: Hidden> RecordBound for Wrap<T> {}
            pub struct Value {}
            impl RecordBound for Value {}
            pub fn take(x: Holder<Value>) -> Value { x.x }
        ";
        with_tcx(|tcx| {
            let interner = std::sync::Arc::new(reussir_syntax::new_threaded_interner());
            let parse = reussir_syntax::parse_with_interner(source, interner.clone());
            assert!(parse.ok(), "{:#?}", parse.errors);
            let prog = surface::program(&parse.root);
            let elab = elaborate(tcx, &prog, &interner);
            assert!(!elab.has_errors(), "{:#?}", elab.reports);
            let closure = export_closure(&elab.mono_input());
            let mut traits: Vec<_> = closure
                .traits
                .iter()
                .map(|&d| elab.defs.path(d).display(elab.resolver))
                .collect();
            traits.sort();
            assert_eq!(
                traits,
                [
                    "Api",
                    "Base",
                    "Hidden",
                    "ImplBound",
                    "Marker",
                    "MethodBound",
                    "RecordBound"
                ]
            );
            assert_eq!(closure.impls.len(), 3);
        });
    }

    /// The trait side of the closure, all rules at once: a `pub` trait
    /// ships; a private trait ships when a shipped body's `TraitCall` or a
    /// shipped binder's bound names it; an unreferenced private trait stays
    /// home; shipped traits pull their impls' methods (generic ones as
    /// walked bodies, ground ones as prototypes), their impl heads, and the
    /// records their associated const types mention into the record
    /// closure; sealed builtins never ship.
    #[test]
    fn export_closure_ships_traits_with_their_impls() {
        let source = "
            pub struct [value] Knob { pub level: i64 }
            pub enum [value] Mode { Off, On(Knob) }
            pub trait Configured { const MODE: Mode = Mode::Off; }
            pub trait Show { fn show(self: Self) -> i64; }
            trait Hidden { fn h(self: Self) -> i64; }
            trait Used { fn u(self: Self) -> i64; }
            trait BoundOnly { fn b(self: Self) -> i64; }
            pub struct P { pub x: i64 }
            pub struct Box<T> { pub v: T }
            impl Show for P { fn show(self: Self) -> i64 { self.x } }
            impl<T : Num> Show for Box<T> { fn show(self: Self) -> i64 { 1 } }
            impl Used for P { fn u(self: Self) -> i64 { 2 } }
            impl Hidden for P { fn h(self: Self) -> i64 { 3 } }
            pub fn go<T : Used>(x: T) -> i64 { x.u() }
            pub fn constrained<T : BoundOnly>(x: T) -> i64 { 7 }
        ";
        with_tcx(|tcx| {
            let interner = std::sync::Arc::new(reussir_syntax::new_threaded_interner());
            let parse = reussir_syntax::parse_with_interner(source, interner.clone());
            assert!(parse.ok(), "parse errors: {:#?}", parse.errors);
            let prog = surface::program(&parse.root);
            let elab = elaborate(tcx, &prog, &interner);
            assert!(
                !elab.has_errors(),
                "elaboration errors: {:#?}",
                elab.reports
            );
            let closure = export_closure(&elab.mono_input());
            let names = |set: &FxHashSet<DefId>| -> Vec<String> {
                let mut v: Vec<String> = set
                    .iter()
                    .map(|d| elab.defs.path(*d).display(elab.resolver))
                    .collect();
                v.sort();
                v
            };
            // `Show` is pub; `Used` rides the TraitCall in `go`; `BoundOnly`
            // rides `constrained`'s binder bound. `Hidden` stays home, and
            // nothing compiler-provided ever ships: not the sealed builtins
            // (`Num` bounds the generic impl) nor the site-less
            // comparison-tower fallback.
            assert_eq!(
                names(&closure.traits),
                ["BoundOnly", "Configured", "Show", "Used"]
            );
            let bodies = names(&closure.bodies);
            assert!(
                bodies.contains(&"Show::Box::show".to_string()),
                "generic impl methods ship as bodies: {bodies:?}"
            );
            let protos = names(&closure.protos);
            for ground in ["Show::P::show", "Used::P::u"] {
                assert!(
                    protos.contains(&ground.to_string()),
                    "ground impl methods ship as prototypes: {protos:?}"
                );
            }
            assert!(
                !protos.contains(&"Hidden::P::h".to_string())
                    && !bodies.contains(&"Hidden::P::h".to_string()),
                "an unshipped trait keeps its impls home: {protos:?} {bodies:?}"
            );
            let records = names(&closure.records);
            assert!(
                records.contains(&"P".to_string()) && records.contains(&"Box".to_string()),
                "impl heads join the record closure: {records:?}"
            );
            assert!(
                records.contains(&"Mode".to_string()) && records.contains(&"Knob".to_string()),
                "associated const types join the record closure: {records:?}"
            );
        });
    }

    /// The closure over one mixed program, all four facts at once: `pub`
    /// generics and the generics they call ship bodies; grounds the shipped
    /// bodies call — and `pub` grounds themselves — ship prototypes; records
    /// reach through prototype signatures and close over fields; strings ride
    /// with the bodies. Ground bodies are never walked, so the closure stops
    /// at the ground boundary: `api` → `bar` ships `bar` as a prototype, but
    /// `baz` — reached only from `bar`'s body, which is compiled here — stays
    /// home (and, through the derived `mono_exports`, may stay `internal`).
    /// Same for a `pub` ground's private callee, and the unreachable helper
    /// ships nowhere.
    #[test]
    fn export_closure_selects_the_shippable_surface() {
        let source = "
            #[kernel] fn kernel_helper(x: Tensor<f32>) -> Tensor<f32> { x }
            #[kernel] pub fn copy(x: Tensor<f32>) -> Tensor<f32> { kernel_helper(x) }
            pub struct Standalone { pub x: i64 }
            struct Unused { value: i64 }
            struct Internal { value: i64 }
            struct Nested { i: Internal }
            fn helper(n: Nested) -> i64 { n.i.value }
            fn deep(x: i64) -> i64 { x + 1 }
            fn mid<T : Num>(x: T) -> i64 {
                let s = match \"tag\" { \"a\" => true, _ => false };
                deep(2) + helper(Nested { i: Internal { value: 3 } })
            }
            fn baz(x: i64) -> i64 { x + 5 }
            fn bar(x: i64) -> i64 { baz(x) }
            fn from_ground(x: i64) -> i64 { x + 3 }
            fn body_only<T>(x: T) -> T { x }
            fn unreachable_helper(x: i64) -> i64 { x + 4 }
            pub fn api<T : Num>(x: T) -> i64 { mid(x) + bar(1) }
            pub fn ground(x: i64) -> i64 { body_only(from_ground(x)) }
            #[cold] fn step(x: i64) -> i64 { x + 6 }
            #[inline] pub fn small(x: i64) -> i64 { step(x) }
        ";
        with_tcx(|tcx| {
            let interner = std::sync::Arc::new(reussir_syntax::new_threaded_interner());
            let parse = reussir_syntax::parse_with_interner(source, interner.clone());
            assert!(parse.ok(), "parse errors: {:#?}", parse.errors);
            let prog = surface::program(&parse.root);
            let elab = elaborate(tcx, &prog, &interner);
            assert!(
                !elab.has_errors(),
                "elaboration errors: {:#?}",
                elab.reports
            );
            let closure = export_closure(&elab.mono_input());
            let names = |set: &FxHashSet<DefId>| -> Vec<String> {
                let mut v: Vec<String> = set
                    .iter()
                    .map(|d| elab.defs.path(*d).display(elab.resolver))
                    .collect();
                v.sort();
                v
            };
            assert_eq!(
                names(&closure.bodies),
                ["api", "copy", "kernel_helper", "mid", "small"]
            );
            assert_eq!(
                names(&closure.protos),
                ["bar", "deep", "ground", "helper", "step"]
            );
            assert_eq!(
                names(&closure.records),
                ["Internal", "Nested", "Standalone"]
            );
            assert_eq!(closure.strings.len(), 2, "{:?}", closure.strings);

            // The printed interface: header first, closure only, prototypes
            // bodyless, functions in path order — and it re-enters through
            // the ordinary HIR parser with the header surfaced.
            let strings: Vec<_> = elab
                .strings
                .entries()
                .into_iter()
                .filter(|(t, _)| closure.strings.contains(t))
                .collect();
            let text = crate::semi::hir::print::Printer::new(&elab.defs, elab.resolver)
                .with_interface(crate::semi::hir::print::InterfaceEmit {
                    format: RRI_FORMAT,
                    package: "demo",
                    producer: "rrc-test",
                    bodies: &closure.bodies,
                    protos: &closure.protos,
                    records: &closure.records,
                    requirements: &elab.feature_requirements,
                    file_root: None,
                })
                .program(&elab.elaborated, &strings, &elab.records, &[]);
            assert!(
                text.starts_with("interface 1 package \"demo\" producer \"rrc-test\";"),
                "{text}"
            );
            assert!(text.contains("fn #deep(v0 (x): i64) -> i64;"), "{text}");
            assert!(
                text.contains("pub fn #ground(v0 (x): i64) -> i64;"),
                "{text}"
            );
            assert!(
                text.contains("#[inline(normal)] pub fn #small(v0 (x): i64) -> i64 {"),
                "{text}"
            );
            // A caller must know the convention of a prototype.
            assert!(
                text.contains("#[cold] fn #step(v0 (x): i64) -> i64;"),
                "{text}"
            );
            assert!(!text.contains("unreachable_helper"), "{text}");
            assert!(!text.contains("from_ground"), "{text}");
            assert!(!text.contains("body_only"), "{text}");
            let api = text.find("fn #api").expect("api printed");
            let mid = text.find("fn #mid").expect("mid printed");
            assert!(api < mid, "functions not in path order:\n{text}");

            let parsed =
                crate::semi::hir::build::parse_program(tcx, &text).expect("interface re-parses");
            let header = parsed.header.expect("header surfaced");
            assert_eq!(header.format, RRI_FORMAT);
            assert_eq!(header.package, "demo");
            assert_eq!(header.producer, "rrc-test");
            assert_eq!(
                parsed.funcs.len(),
                closure.bodies.len() + closure.protos.len()
            );
            let body_of = |name: &str| {
                parsed
                    .funcs
                    .iter()
                    .find(|f| parsed.defs.path(f.def).display(&parsed.names) == name)
                    .unwrap_or_else(|| panic!("{name} missing"))
                    .body
                    .is_some()
            };
            assert!(body_of("api") && body_of("mid"));
            assert!(body_of("copy") && body_of("kernel_helper"));
            assert!(!body_of("deep") && !body_of("ground") && !body_of("helper"));
            assert!(!body_of("bar"));
        });
    }
}
