//! The package export closure: what `--emit rri` ships, computed over the
//! elaborated HIR. See *agentic-note*: design-rri.
//!
//! An `.rri` interface must let a foreign package type-check against this one
//! and monomorphize its generics locally. That fixes the contents exactly:
//!
//! - every `pub` **generic** ships with its full body (the foreign compilation
//!   re-instantiates it), and so does every generic those bodies transitively
//!   call, `pub` or not;
//! - a function marked `#[inline]` ships like a generic: with its body;
//! - every other ground function the shipped surface mentions — `pub` grounds, and
//!   any ground a shipped body calls — ships as a bodyless **prototype**: its
//!   symbol stays externally linkable in this package's artifacts (the
//!   [`mono_exports`](super::mono::mono_exports) guarantee from the linkage
//!   side, which is *derived from this closure* so the two cannot drift);
//! - every **record** the shipped signatures, bodies, associated const
//!   types, or shipped record fields mention ships in full (layout
//!   resolution downstream needs fields), closed to a fixed point over field
//!   types;
//! - **strings** shipped bodies reference travel with them.
//!
//! All of these are items of this package. An interface names an item of a
//! dependency by its path, and only the interface of the dependency has the
//! item, so a consumer must load all transitive dependencies.
//!
//! Trampolines (`#[main]`, `extern "C" trampoline`) never ship: they are this
//! package's own link surface and its monomorphization roots, not something a
//! consumer may re-instantiate.

use reussir_syntax::kind::TokenKey;
use rustc_hash::FxHashSet;
use std::collections::VecDeque;

use crate::semi::ctxt::{FuncProto, RecordFields};
use crate::semi::hir::{DecisionTree, ExprKind, Function, InlineMode, SwitchCases};
use crate::semi::traits::{ImplDef, ImplId, TraitDb, TraitDef, TraitId};
use crate::semi::ty::{DefId, GenericId, Ty, TyKind};
use crate::surface::Visibility;
use crate::utils::string::StringToken;

use super::mono::{MonoInput, for_each_expr};

/// Whether a trait belongs in an export closure at all: a trait of a
/// dependency does not, and compiler-provided declarations — the
/// construction-time builtins and the site-less comparison-tower fallback —
/// never ship; a consumer session re-registers them from the compiler
/// itself. A *declared* sealed trait (`core`'s numeric tower) ships like any
/// other.
fn exportable(input: &MonoInput<'_, '_>, t: &TraitDef<'_>) -> bool {
    !t.compiler_provided() && input.declares(t.def)
}

/// Whether the impl block is in this package. The orphan rule ties each impl to
/// the package of its trait or of its self type, and no dependency can name an
/// item of this package.
fn declares_impl(input: &MonoInput<'_, '_>, db: &TraitDb<'_>, imp: &ImplDef<'_>) -> bool {
    input.declares(db.trait_def(imp.trait_ref.trait_id).def)
        || matches!(*imp.self_ty.kind(), TyKind::Record { def, .. } if input.declares(def))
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
    /// Functions shipped whole — signature and body (or `ffi` body): the
    /// `pub` generics and `#[inline]` functions, and every generic or
    /// `#[inline]` function that their bodies transitively call.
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
    has_shipped_body(&func.generics, func.is_kernel, func.inline)
}

/// [`ships_body`] for a function of a dependency.
pub(super) fn imports_body(func: &FuncProto<'_>) -> bool {
    has_shipped_body(&func.generics, func.is_kernel, func.inline)
}

fn has_shipped_body(
    generics: &[(TokenKey, GenericId)],
    is_kernel: bool,
    inline: Option<InlineMode>,
) -> bool {
    !generics.is_empty() || is_kernel || inline.is_some()
}

/// Compute the export closure of an elaborated program.
///
/// Seeds: `pub` generics and `#[inline]` functions (into
/// [`ExportClosure::bodies`], walked) and the other `pub` grounds (into [`ExportClosure::protos`], not walked — their bodies are
/// compiled here and only the symbol crosses). Walking a body classifies each
/// call target the same way and collects the types and strings it mentions;
/// the record set then closes over field types.
///
/// Only this package's own items seed or join the closure: the imported ones
/// (`MonoInput::externs`) are a dependency's surface, and a consumer never
/// re-exports its dependency.
pub fn export_closure(input: &MonoInput<'_, '_>) -> ExportClosure {
    let by_def: rustc_hash::FxHashMap<DefId, &crate::semi::hir::Function<'_>> =
        input.elaborated.iter().map(|f| (f.def, f)).collect();
    let mut closure = ExportClosure::default();
    let mut tys: FxHashSet<Ty<'_>> = FxHashSet::default();

    let db = input.traits.db;
    let mut queue: VecDeque<DefId> = VecDeque::new();
    let mut trait_queue: VecDeque<TraitId> = VecDeque::new();
    for f in input.elaborated {
        if f.visibility != Visibility::Public {
            continue;
        }
        if !ships_body(f) {
            closure.protos.insert(f.def);
        } else if closure.bodies.insert(f.def) {
            queue.push_back(f.def);
        }
    }
    // This package's lang-bound records — the former anchors, `Ordering` —
    // always ship: they are declaration sites consumers bind, whether or not
    // a shipped type mentions them.
    closure.records.extend(
        input
            .lang
            .keys()
            .filter(|def| input.records.contains_key(def) && input.declares(**def)),
    );
    // `pub` traits seed the trait closure (compiler-provided traits never
    // ship — see `exportable`).
    if let Some(db) = db {
        for id in (0..db.traits_len() as u32).map(TraitId) {
            let t = db.trait_def(id);
            if exportable(input, t)
                && t.visibility == Visibility::Public
                && closure.traits.insert(t.def)
            {
                trait_queue.push_back(id);
            }
        }
    }
    let mut impls: Vec<&ImplDef<'_>> = db
        .into_iter()
        .flat_map(|db| db.impls().filter(|imp| declares_impl(input, db, imp)))
        .collect();
    // The fn queue and the trait queue feed each other: a shipped body's
    // `TraitCall` (or a shipped binder's bound) ships a trait; a shipped
    // trait ships its impls, whose generic methods are walked bodies.
    loop {
        while let Some(def) = queue.pop_front() {
            let Some(func) = by_def.get(&def) else {
                continue;
            };
            for (_, _, t) in &func.params {
                tys.insert(*t);
            }
            tys.insert(func.return_ty);
            if let (Some(db), Some(env)) = (db, input.traits.env) {
                for (_, g) in &func.generics {
                    for &bound in env
                        .get(g.0 as usize)
                        .map(|i| i.bounds.as_slice())
                        .unwrap_or(&[])
                    {
                        let t = db.trait_def(bound);
                        if exportable(input, t) && closure.traits.insert(t.def) {
                            trait_queue.push_back(bound);
                        }
                    }
                }
            }
            let Some(body) = func.body.as_ref() else {
                // A generic `#[ffi(import)]`: its texture is the body; nothing
                // to walk, the signature types above are its whole reach.
                continue;
            };
            for_each_expr(body, &mut |e| {
                tys.insert(e.ty);
                tys.extend(e.kind.ty_args());
                match &e.kind {
                    ExprKind::GlobalStr(s) => {
                        closure.strings.insert(*s);
                    }
                    ExprKind::Match(_, tree) => pattern_strings(tree, &mut closure.strings),
                    ExprKind::FuncCall { target, .. } | ExprKind::Launch { target, .. } => {
                        let Some(callee) = by_def.get(target) else {
                            return;
                        };
                        if !ships_body(callee) {
                            closure.protos.insert(*target);
                        } else if closure.bodies.insert(*target) {
                            queue.push_back(*target);
                        }
                    }
                    ExprKind::TraitCall { trait_def, .. }
                    | ExprKind::TraitConst { trait_def, .. } => {
                        if input.declares(*trait_def)
                            && closure.traits.insert(*trait_def)
                            && let Some(db) = db
                            && let Some(id) = db.trait_by_def(*trait_def)
                        {
                            trait_queue.push_back(id);
                        }
                    }
                    _ => {}
                }
            });
        }
        let Some(db) = db else {
            break;
        };
        while let Some(id) = trait_queue.pop_front() {
            let t = db.trait_def(id);
            for sup in &t.supertraits {
                let s = db.trait_def(sup.trait_id);
                if exportable(input, s) && closure.traits.insert(s.def) {
                    trait_queue.push_back(sup.trait_id);
                }
            }
            for m in &t.methods {
                tys.extend(m.params.iter().copied());
                tys.insert(m.ret);
            }
            // A const's value (the trait's default or an impl's) has the
            // declared type, so that type alone closes the records it mentions.
            for c in &t.assoc_consts {
                tys.insert(c.ty);
            }
            tys.extend(t.assoc_tys.iter().filter_map(|a| a.default));
        }
        // Expand the impls whose trait a consumer can name now, then drain the
        // fn queue they may refill.
        let shipped: Vec<_> = impls
            .extract_if(.., |imp| {
                let def = db.trait_def(imp.trait_ref.trait_id).def;
                closure.traits.contains(&def) || !input.declares(def)
            })
            .collect();
        if shipped.is_empty() {
            break;
        }
        for imp in shipped {
            closure.impls.insert(imp.id);
            tys.extend(imp.trait_ref.args.iter().copied());
            tys.extend(imp.assoc_tys.iter().flatten().copied());
            for &m in &imp.methods {
                let Some(func) = by_def.get(&m) else {
                    continue;
                };
                // A consumer instantiates generic impl methods itself (the
                // `_RI` symbols dedup `weak_odr`); ground ones compile here
                // and only the symbol crosses.
                if !ships_body(func) {
                    closure.protos.insert(m);
                } else if closure.bodies.insert(m) {
                    queue.push_back(m);
                }
            }
        }
    }
    // Prototype signatures are surface too: a consumer type-checks calls
    // against them, and lowering a call inside an instantiated body needs
    // the same types the producer saw.
    for def in &closure.protos {
        let Some(func) = by_def.get(def) else {
            continue;
        };
        for (_, _, t) in &func.params {
            tys.insert(*t);
        }
        tys.insert(func.return_ty);
    }
    // Close records over the collected types, then over field types to a
    // fixed point (the loader resolves layouts through those fields).
    let mut record_queue: VecDeque<DefId> = VecDeque::new();
    for t in tys {
        note_records(input, t, &mut closure.records, &mut record_queue);
    }
    while let Some(def) = record_queue.pop_front() {
        let Some(rec) = input.records.get(&def) else {
            continue;
        };
        let member_tys: Vec<Ty<'_>> = match &rec.fields {
            Some(RecordFields::Named(fs)) => fs.iter().map(|(_, t, _, _)| *t).collect(),
            Some(RecordFields::Unnamed(fs)) => fs.iter().map(|(t, _, _)| *t).collect(),
            Some(RecordFields::Variants(vs)) => {
                vs.iter().flat_map(|v| v.fields.iter().copied()).collect()
            }
            Some(RecordFields::Unit | RecordFields::Opaque) | None => Vec::new(),
        };
        for t in member_tys {
            note_records(input, t, &mut closure.records, &mut record_queue);
        }
    }
    closure
}

/// Note every record of this package that a type's structure mentions,
/// queueing fresh ones for the field-closure pass.
fn note_records<'tcx>(
    input: &MonoInput<'_, 'tcx>,
    ty: Ty<'tcx>,
    records: &mut FxHashSet<DefId>,
    queue: &mut VecDeque<DefId>,
) {
    ty.walk(&mut |t| {
        if let TyKind::Record { def, .. } = *t.kind()
            && input.declares(def)
            && records.insert(def)
        {
            queue.push_back(def);
        }
    });
}

/// Collect the strings that the patterns of a `match` compare with.
fn pattern_strings(tree: &DecisionTree<'_>, strings: &mut FxHashSet<StringToken>) {
    match tree {
        DecisionTree::Uncovered | DecisionTree::Unreachable | DecisionTree::Leaf { .. } => {}
        DecisionTree::Guard {
            success, failure, ..
        } => {
            pattern_strings(success, strings);
            pattern_strings(failure, strings);
        }
        DecisionTree::Switch { cases, .. } => {
            if let SwitchCases::String { cases, .. } = cases {
                strings.extend(cases.iter().map(|(token, _)| *token));
            }
            for tree in cases.trees() {
                pattern_strings(tree, strings);
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::semi::elaborate;
    use crate::{surface, with_tcx};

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
            fn unreachable_helper(x: i64) -> i64 { x + 4 }
            pub fn api<T : Num>(x: T) -> i64 { mid(x) + bar(1) }
            pub fn ground(x: i64) -> i64 { from_ground(x) }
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
            assert_eq!(names(&closure.bodies), ["api", "mid", "small"]);
            assert_eq!(
                names(&closure.protos),
                ["bar", "deep", "ground", "helper", "step"]
            );
            assert_eq!(names(&closure.records), ["Internal", "Nested"]);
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
            let api = text.find("fn #api").expect("api printed");
            let mid = text.find("fn #mid").expect("mid printed");
            assert!(api < mid, "functions not in path order:\n{text}");

            let parsed =
                crate::semi::hir::build::parse_program(tcx, &text).expect("interface re-parses");
            let header = parsed.header.expect("header surfaced");
            assert_eq!(header.format, RRI_FORMAT);
            assert_eq!(header.package, "demo");
            assert_eq!(header.producer, "rrc-test");
            assert_eq!(parsed.funcs.len(), 8);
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
            assert!(!body_of("deep") && !body_of("ground") && !body_of("helper"));
            assert!(!body_of("bar"), "ground bodies never ship");
        });
    }
}
