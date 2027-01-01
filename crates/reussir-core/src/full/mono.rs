//! Monomorphization: the Semi → Full lowering driver.
//!
//! Elaboration leaves functions polymorphic. Monomorphization specializes them
//! and **lowers** them into the [`crate::full::mir`]: starting from a set of
//! **roots**, it instantiates each reachable function at every concrete
//! type-argument tuple it is used with, grounds its types (see
//! [`crate::full::subst`]), resolves every callee to its v0 [`mir::Symbol`] (see
//! [`crate::full::mangle`]), and **erases the generic apparatus** — the MIR has
//! no type arguments on any node and dispatches purely by interned symbol.
//!
//! # Roots
//!
//! Every **local** non-generic function (emitted even if uncalled —
//! whole-program DCE is the backend's job) plus every trampoline target.
//! Generic functions are emitted once per distinct instantiation discovered
//! from a reachable body. Imported functions ([`MonoExterns`]) are never
//! roots: they are reached only through calls, instantiating from their
//! shipped bodies or lowering to declarations from their prototypes.
//!
//! # Worklist
//!
//! An [`Instance`] is `(DefId, &[Ty])`; its interned type-argument slice compares
//! by element pointer-identity, so structurally-equal instantiations collapse to
//! one entry. Popping an instance lowers its body to MIR; each `FuncCall` found
//! there resolves to a callee symbol *and* enqueues that callee instance, so
//! discovery and symbol resolution happen in the same pass.
//!
//! # Regional check at the call boundary
//!
//! Some generics must be instantiated *regional* — only regional records can be
//! flex or occupy a `[field]` link. The elaborator records these requirements
//! (the `[flex]`/`[field]` colorings are dropped on a bare generic, as in the
//! reference, but the implied requirement is kept):
//!
//! * `Function::regional_generics` — a generic used at a `[flex]` position
//!   (`bar: [flex] T`) or assigned into a flex link in the body;
//! * `Record::regional_generics` — a generic at the head of a `[field]` link
//!   (`inner: [field] T`).
//!
//! Mono verifies them here — when a function instance is popped, and when a
//! record instance is finalized — reporting any non-regional (value/shared)
//! instantiation. The *flexivity* rules (flex capture/return/assign) are a
//! separate concern enforced at the Semi stage on concrete records, not here.
//!
//! # `Arc` inner check at the instantiation boundary
//!
//! `ty_eval` rejects a concrete `Arc` inner that is not a shared rc box (a
//! `[shared]` record, an array, or a closure) but lets a generic inner
//! (`Arc<T>`) through. An instantiation — e.g. a trampoline's explicit type
//! arguments — is the first point where such a type grounds, so mono re-walks
//! every substituted type and reports any `Arc<i32>`/`Arc<Cell<…>>` it finds
//! (see [`arc_inner_rejection`]).

use std::collections::VecDeque;

use indexmap::IndexSet;
use lasso::Rodeo;
use rustc_hash::{FxBuildHasher, FxHashMap, FxHashSet};

use reussir_syntax::kind::{Resolver, TokenKey};
use reussir_syntax::source::FileId;

use crate::full::ffi as ffi_render;
use crate::full::ffi::{FfiCtx, WrapperDecl, WrapperParam};
use crate::full::mangle::Mangler;
use crate::full::mir;
use crate::full::subst::{Grounding, Subst, subst_ty};
use crate::literal;
use crate::semi::ctxt::{
    DefaultCap, Elaborator, FfiImport, FfiPrelude, Record, RecordFields, Report, Severity,
    TrampolineRoot, TransformScript,
};
use crate::semi::externs::items::ExternItems;
use crate::semi::externs::table::Records;
use crate::semi::hir::{self, CmpOp, DecisionTree, Expr, ExprKind, Function, SwitchCases};
use crate::semi::resolve::DefTable;
use crate::semi::traits::sync::{NotSyncReason, SyncEnv, SyncVerdict, Witness, wf_arc};
use crate::semi::ty::{BigIntTy, FpTy, IntTy, bigint_cast_rejection};
use crate::semi::ty::{DefId, Flexivity, Ty, TyCtxt, TyKind};
use crate::semi::ty_eval::arc_inner_rejection;
use crate::surface::Span;
use crate::utils::string::StringToken;

/// Exactly the part of an [`Elaborator`] that monomorphization reads. Taking
/// this rather than the whole elaborator lets a program **reconstructed from the
/// textual HIR** — which has no traits/inference/builtins, only the elaborated
/// functions, records, and trampoline roots — be monomorphized identically.
pub struct MonoInput<'a, 'tcx> {
    pub drop_order: Option<crate::drop_order::DropOrder>,
    pub tcx: &'a TyCtxt<'tcx>,
    pub defs: &'a DefTable<'a>,
    pub resolver: &'a dyn Resolver<TokenKey>,
    pub elaborated: &'a [Function<'tcx>],
    pub records: &'a Records<'a, 'tcx>,
    pub trampolines: &'a [TrampolineRoot<'tcx>],
    pub transform_anchors: &'a [DefId],
    pub transform_scripts: &'a [TransformScript],
    pub ffi_imports: &'a FxHashMap<DefId, FfiImport>,
    pub ffi_preludes: &'a [FfiPrelude],
    pub strings: Vec<(StringToken, String)>,
    /// The dependency-interface tables (`--extern`); empty defaults for a
    /// single-package compilation.
    pub externs: MonoExterns<'a, 'tcx>,
    /// The trait tables `TraitCall` resolution and the export closure read;
    /// default-empty inputs monomorphize exactly as before trait items
    /// existed (dumps predating trait serialization keep their output).
    pub traits: MonoTraits<'a, 'tcx>,
    /// The session's `#[lang]` bindings, def-keyed: `TraitCall` resolution
    /// recognizes the comparison tower through them (a selected method-less
    /// compiler impl of an operator trait lowers intrinsically). Empty for
    /// re-entered dumps predating lang serialization.
    pub lang: FxHashMap<DefId, crate::semi::lang::LangItem>,
    /// Which local ground functions this compiler can lower.
    pub features: MonoFeatures<'a>,
}

/// The feature side of a [`MonoInput`]: a local ground function that needs a
/// feature outside `lowered` is never a root. It stays in the export surface,
/// and consumers that call it are rejected by the elaborator, so nothing
/// lowered here refers to it.
#[derive(Default, Clone, Copy)]
pub struct MonoFeatures<'a> {
    /// The features each local function needs ([`Elaborator::feature_requirements`]);
    /// `None` when every function can be lowered.
    pub requirements: Option<&'a FxHashMap<DefId, crate::feature::FeatureSet>>,
    pub lowered: crate::feature::FeatureSet,
}

impl MonoFeatures<'_> {
    fn lowers(&self, def: DefId) -> bool {
        self.requirements
            .and_then(|needs| needs.get(&def))
            .is_none_or(|&needed| self.lowered.missing(needed).is_empty())
    }
}

/// The trait side of a [`MonoInput`]: the session registry (for resolving
/// `TraitCall`s and shipping impls) and the per-generic bound environment
/// (for shipping bound-referenced traits).
#[derive(Default, Clone, Copy)]
pub struct MonoTraits<'a, 'tcx> {
    /// `None` for inputs with no trait tables — a parsed dump until the
    /// extern-reload pass rebuilds a registry from its trait items.
    pub db: Option<&'a crate::semi::traits::TraitDb<'a, 'tcx>>,
    /// Declared bounds per local generic, dense by `GenericId`.
    pub env: Option<&'a [crate::semi::ctxt::GenericInfo]>,
}

/// What loaded dependency interfaces contribute to monomorphization: the
/// tables that an [`Elaborator`] has after `declare_extern_packages`.
///
/// Imported functions join instantiation lookup but are **never
/// roots** — a ground import compiles in its own package and only its symbol
/// crosses the boundary — and never join the export closure
/// ([`super::interface::export_closure`]: a consumer does not re-export its
/// dependency). An enqueued instance whose imported function carries a body
/// instantiates here exactly like a local one (its `_RI` symbol dedups
/// `weak_odr` against any other emitter); a bodyless prototype lowers to a
/// `mir::Function` declaration the link resolves against the dependency's
/// artifact.
#[derive(Default)]
pub struct MonoExterns<'a, 'tcx> {
    pub items: Option<&'a ExternItems<'a, 'tcx>>,
    /// String literals imported bodies reference. Tokens are
    /// content-addressed, so they merge into the program's table by token.
    pub strings: &'a [(StringToken, String)],
    /// Preludes of the imported ffi bodies' files (file ids already remapped
    /// into the consumer's cache, so the per-file pairing holds).
    pub ffi_preludes: &'a [FfiPrelude],
}

impl MonoInput<'_, '_> {
    /// Whether the item belongs to this package, not to a dependency.
    pub(super) fn declares(&self, def: DefId) -> bool {
        !def.is_extern()
    }
}

impl<'a, 'tcx> Elaborator<'a, 'tcx> {
    /// Borrow this elaborator as the [`MonoInput`] mono consumes.
    pub fn mono_input(&self) -> MonoInput<'_, 'tcx> {
        MonoInput {
            drop_order: None,
            tcx: self.tcx,
            defs: &self.defs,
            resolver: self.resolver,
            elaborated: &self.elaborated,
            records: &self.records,
            trampolines: &self.trampolines,
            transform_anchors: &self.transform_anchors,
            transform_scripts: &self.transform_scripts,
            ffi_imports: &self.ffi_imports,
            ffi_preludes: &self.ffi_preludes,
            strings: self.strings.entries(),
            externs: MonoExterns {
                items: self.externs.as_deref(),
                strings: &self.extern_strings,
                ffi_preludes: &self.extern_ffi_preludes,
            },
            traits: MonoTraits {
                db: Some(&self.traits),
                env: Some(&self.generics),
            },
            lang: self.lang.declared_by_def(),
            features: MonoFeatures {
                requirements: Some(&self.feature_requirements),
                lowered: self.lowered_features,
            },
        }
    }
}

/// A ground instantiation of a top-level item: its [`DefId`] applied to an
/// interned tuple of concrete type arguments (empty for a non-generic item).
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub struct Instance<'tcx> {
    pub def: DefId,
    pub ty_args: &'tcx [Ty<'tcx>],
    /// The atomic lifting of a built-in integer method: the instance in the
    /// `Arc<Nat>`/`Arc<Int>` world (see [`LiftedMethods`]).
    pub atomic: bool,
}

/// The private functions that another package can use. The other private
/// functions are local to this package, and their linkage can be `internal`.
///
/// The body of a `pub` generic, `#[inline]` or kernel function is compiled
/// wherever it is used, and so is each such function that it calls: another
/// package can define the same symbol, and the linker keeps one definition. A
/// different function that such a body calls is compiled here only, and the
/// foreign code refers to its symbol. The bodies of the other `pub` functions
/// do not leave this package, so their callees are not in the set.
pub fn mono_exports(input: &MonoInput<'_, '_>) -> FxHashSet<DefId> {
    use crate::surface::Visibility::Private;

    // Derived from the interface export closure, which selects what the
    // `.rri` has. One traversal, so the linkage promise and the `.rri`
    // contents cannot drift.
    let by_def: FxHashMap<DefId, &Function<'_>> =
        input.elaborated.iter().map(|f| (f.def, f)).collect();
    let closure = super::interface::export_closure(input);
    closure
        .protos
        .into_iter()
        .chain(closure.bodies)
        .filter(|def| by_def.get(def).is_some_and(|f| f.visibility == Private))
        .collect()
}

/// Visit every expression node under `expr` — through closure bodies, match
/// arm bodies, and guards — in pre-order. The single canonical body walk:
/// derive per-fact walkers (call targets, mentioned types, string literals)
/// from it instead of re-encoding the `ExprKind` shape.
pub(crate) fn for_each_expr<'e, 'tcx>(expr: &'e Expr<'tcx>, f: &mut impl FnMut(&'e Expr<'tcx>)) {
    use ExprKind::*;
    f(expr);
    match &expr.kind {
        GlobalStr(_)
        | ConstChar(_)
        | ConstInt(_)
        | ConstFloat(_)
        | ConstBool(_)
        | ConstSeq(_)
        | TypeOffset(_)
        | Var(_)
        | TraitConst { .. }
        | Poison => {}
        Negate(e) | Not(e) | Cast(e, _) | RegionRun(e) | Proj(e, _) => {
            for_each_expr(e, f);
        }
        Arith(a, _, b) | Cmp(a, _, b) | Assign(a, _, b) => {
            for_each_expr(a, f);
            for_each_expr(b, f);
        }
        While {
            initial,
            condition,
            body,
            ..
        } => {
            for_each_expr(initial, f);
            for_each_expr(condition, f);
            for_each_expr(body, f);
        }
        If(c, t, e) => {
            for_each_expr(c, f);
            for_each_expr(t, f);
            for_each_expr(e, f);
        }
        Match(scrutinee, tree) => {
            for_each_expr(scrutinee, f);
            tree_exprs(tree, f);
        }
        Let { value, .. } => for_each_expr(value, f),
        Seq(es) | Tuple(es) => es.iter().for_each(|e| for_each_expr(e, f)),
        Launch { args, .. } | FuncCall { args, .. } | TraitCall { args, .. } => {
            args.iter().for_each(|e| for_each_expr(e, f));
        }
        // Compound/variant targets name records, not functions; only their
        // arguments contain expressions.
        CompoundCall { args, .. }
        | VariantCall { args, .. }
        | Intrinsic { args, .. }
        | ArrayOp { args, .. }
        | TensorOp { args, .. } => {
            args.iter().for_each(|e| for_each_expr(e, f));
        }
        NullableCall(inner) => {
            if let Some(e) = inner {
                for_each_expr(e, f);
            }
        }
        Closure(c) | Async(c) => for_each_expr(&c.body, f),
        ClosureCall { target, args } => {
            for_each_expr(target, f);
            args.iter().for_each(|e| for_each_expr(e, f));
        }
    }
}

/// The sub-trees of a switch.
fn switch_subtrees<'e, 'tcx>(cases: &'e SwitchCases<'tcx>) -> Vec<&'e DecisionTree<'tcx>> {
    match cases {
        SwitchCases::Int {
            cases,
            ranges,
            default,
        } => cases
            .iter()
            .map(|(_, tree)| tree)
            .chain(ranges.iter().map(|(_, tree)| tree))
            .chain([&**default])
            .collect(),
        SwitchCases::Bool { if_true, if_false } => vec![if_true, if_false],
        SwitchCases::Char { cases, default } => cases
            .iter()
            .map(|(_, tree)| tree)
            .chain([&**default])
            .collect(),
        SwitchCases::Ctor(trees) => trees.iter().collect(),
        SwitchCases::String { cases, default } => cases
            .iter()
            .map(|(_, tree)| tree)
            .chain([&**default])
            .collect(),
        SwitchCases::Nullable { non_null, null } => vec![non_null, null],
    }
}

/// A path that a pattern or a chain of projections reads from its scrutinee
/// or its base.
struct MemberRead<'e> {
    path: &'e [u32],
    /// The variant that the pattern chose for the enum at each path above.
    arms: Vec<(&'e [u32], usize)>,
    /// A constructor switch reads the tag in the box at `path`. A binding, a
    /// projection and the other switches take the value at `path` as it is.
    reads_box: bool,
}

impl<'e> MemberRead<'e> {
    fn new(path: &'e [u32], arms: &[(&'e [u32], usize)], reads_box: bool) -> Self {
        MemberRead {
            path,
            arms: arms.to_vec(),
            reads_box,
        }
    }
}

/// Collect each path that `tree` reads from its scrutinee. `arms` has the
/// variant of each constructor switch on the way to `tree`.
fn tree_reads<'e>(
    tree: &'e DecisionTree<'_>,
    arms: &mut Vec<(&'e [u32], usize)>,
    reads: &mut Vec<MemberRead<'e>>,
) {
    let bound = |(_, path): &'e (hir::VarId, hir::PatVarRef)| &path.0[..];
    match tree {
        DecisionTree::Uncovered | DecisionTree::Unreachable => {}
        DecisionTree::Leaf { bindings, .. } => {
            let paths = bindings.iter().map(bound);
            reads.extend(paths.map(|path| MemberRead::new(path, arms, false)));
        }
        DecisionTree::Guard {
            bindings,
            success,
            failure,
            ..
        } => {
            let paths = bindings.iter().map(bound);
            reads.extend(paths.map(|path| MemberRead::new(path, arms, false)));
            tree_reads(success, arms, reads);
            tree_reads(failure, arms, reads);
        }
        DecisionTree::Switch {
            scrutinee,
            cases: SwitchCases::Ctor(trees),
        } => {
            reads.push(MemberRead::new(&scrutinee.0, arms, true));
            for (variant, tree) in trees.iter().enumerate() {
                arms.push((&scrutinee.0, variant));
                tree_reads(tree, arms, reads);
                arms.pop();
            }
        }
        // A switch on a scalar, a string or a `Nullable`.
        DecisionTree::Switch { scrutinee, cases } => {
            reads.push(MemberRead::new(&scrutinee.0, arms, false));
            for tree in switch_subtrees(cases) {
                tree_reads(tree, arms, reads);
            }
        }
    }
}

fn tree_exprs<'e, 'tcx>(tree: &'e DecisionTree<'tcx>, f: &mut impl FnMut(&'e Expr<'tcx>)) {
    use DecisionTree::*;
    match tree {
        Uncovered | Unreachable => {}
        Leaf { body, .. } => for_each_expr(body, f),
        Guard {
            guard,
            success,
            failure,
            ..
        } => {
            for_each_expr(guard, f);
            tree_exprs(success, f);
            tree_exprs(failure, f);
        }
        Switch { cases, .. } => cases.trees().iter().for_each(|t| tree_exprs(t, f)),
    }
}

/// The methods of the built-in integers' `core` enums that lift onto an
/// `Arc<Nat>`/`Arc<Int>` receiver: ground, with an integer receiver and a
/// signature the atomic coloring maps structurally (see [`Ty::is_liftable`]).
/// Each has an atomic instance besides its plain one.
struct LiftedMethods<'a, 'tcx> {
    /// The paths of the enums.
    enums: Vec<&'a [TokenKey]>,
    defs: &'a DefTable<'a>,
    externs: Option<&'a ExternItems<'a, 'tcx>>,
    /// The methods of this package.
    own: FxHashSet<DefId>,
}

impl<'a, 'tcx> LiftedMethods<'a, 'tcx> {
    fn new(input: &MonoInput<'a, 'tcx>) -> Self {
        use crate::semi::lang::LangItem;
        let enums = input.lang.iter();
        let enums = enums.filter(|(_, item)| matches!(item, LangItem::Nat | LangItem::Int));
        let mut lifted = Self {
            enums: enums
                .map(|(def, _)| input.defs.path(*def).0.as_slice())
                .collect(),
            defs: input.defs,
            externs: input.externs.items,
            own: FxHashSet::default(),
        };
        let own = input.elaborated.iter().filter(|f| {
            let mut params = f.params.iter().map(|&(_, _, ty)| ty);
            lifted.is_method(f.def)
                && f.generics.is_empty()
                && !f.is_kernel
                && has_liftable_signature(&mut params, f.return_ty)
        });
        let own = own.map(|f| f.def).collect();
        lifted.own = own;
        lifted
    }

    fn is_method(&self, def: DefId) -> bool {
        let path = self.defs.path(def).0.split_last();
        path.is_some_and(|(_, parent)| self.enums.contains(&parent))
    }

    fn contains(&self, def: DefId) -> bool {
        if !def.is_extern() {
            return self.own.contains(&def);
        }
        let proto = || self.externs?.proto(def);
        self.is_method(def)
            && proto().is_some_and(|f| {
                let mut params = f.params.iter().map(|&(_, ty)| ty);
                f.generics.is_empty()
                    && !f.is_kernel
                    && has_liftable_signature(&mut params, f.return_ty)
            })
    }
}

fn has_liftable_signature<'tcx>(
    params: &mut dyn Iterator<Item = Ty<'tcx>>,
    return_ty: Ty<'tcx>,
) -> bool {
    params.next().is_some_and(|receiver| {
        matches!(receiver.bigint(), Some((_, false)))
            && receiver.is_liftable()
            && params.chain([return_ty]).all(|ty| ty.is_liftable())
    })
}

/// Monomorphize an elaborated program into its ground Full MIR, alongside any
/// diagnostics raised by the call-boundary regional check.
pub fn monomorphize<'a, 'tcx>(input: &MonoInput<'a, 'tcx>) -> (mir::Program<'tcx>, Vec<Report>) {
    let tcx: &'a TyCtxt<'tcx> = input.tcx;
    let locals: FxHashMap<DefId, &Function<'tcx>> =
        input.elaborated.iter().map(|f| (f.def, f)).collect();
    let exports = mono_exports(input);

    let mut driver = Driver {
        tcx,
        ground: Grounding::new(tcx, input.traits.db),
        resolver: input.resolver,
        defs: input.defs,
        traits: input.traits,
        mangler: Mangler::new(input.defs, input.resolver),
        symbols: Rodeo::default(),
        queue: VecDeque::new(),
        seen: FxHashSet::default(),
        origins: FxHashMap::default(),
        records: IndexSet::default(),
        record_defs: input.records,
        reported_arcs: FxHashSet::default(),
        sync_traits: [
            Some(crate::semi::traits::builtins::Builtins::IDS.sync),
            input.traits.db.and_then(|db| {
                input.lang.iter().find_map(|(&def, &item)| {
                    (item == crate::semi::lang::LangItem::Sync)
                        .then(|| db.trait_by_def(def))
                        .flatten()
                })
            }),
        ],
        sync_checked_records: FxHashSet::default(),
        cur_instance: None,
        reported_params: FxHashSet::default(),
        reports: Vec::new(),
        cur_file: FileId::ROOT,
        ids: mir::ExprIdGen::default(),
        lang: &input.lang,
        synthetic_cmps: FxHashMap::default(),
        bridge_attempts: FxHashSet::default(),
        synthetic_fns: Vec::new(),
        inside_kernel: false,
        kernel_functions: {
            let kernels = input.elaborated.iter().filter(|f| f.is_kernel);
            kernels.map(|f| f.def).collect()
        },
        lifted: LiftedMethods::new(input),
        externs: input.externs.items,
    };

    // Seed roots: every *local* non-generic function, then every trampoline
    // target. Imported grounds must not seed — their definitions live in the
    // dependency's artifact and only calls reach them (as declarations).
    for f in input.elaborated {
        if f.generics.is_empty() && input.features.lowers(f.def) {
            driver.enqueue(f.def, tcx.intern_tys(&[]), false, f.span);
            // A lifted method's atomic instance is compiled where its body
            // is, like its plain one; consumers only declare it.
            if driver.lifted.contains(f.def) {
                driver.enqueue(f.def, tcx.intern_tys(&[]), true, f.span);
            }
        }
    }
    for t in input.trampolines {
        driver.enqueue(t.target, tcx.intern_tys(&t.ty_args), false, None);
    }

    // FFI accumulators. `ffi_mangler` is a second (stateless) mangler the
    // rendering closures borrow, keeping `driver` free for mutation.
    let ffi_mangler = Mangler::new(input.defs, input.resolver);
    let instance_symbol =
        |def: DefId, args: &'tcx [Ty<'tcx>]| ffi_mangler.mangle_instance(def, args);
    let mut ffi_imports_out: Vec<mir::FfiImport> = Vec::new();
    let mut ffi_textures: Vec<mir::FfiTexture> = Vec::new();
    let mut import_trampolines: Vec<mir::Trampoline> = Vec::new();
    // Shared-record wrappers referenced by any texture, keyed by instance
    // symbol (deterministic order) — each becomes one acquire/release pair.
    let mut glue: std::collections::BTreeMap<String, WrapperDecl<'tcx>> =
        std::collections::BTreeMap::new();
    let mut ffi_trait_glue: std::collections::BTreeMap<String, mir::FfiTraitGlue<'tcx>> =
        std::collections::BTreeMap::new();
    let mut bridge_scanned_records: FxHashSet<(DefId, &'tcx [Ty<'tcx>])> = FxHashSet::default();
    let mut closed_record_count = 0;

    let mut functions = Vec::new();
    while let Some(inst) = {
        // Reaching an empty queue is a fixed-point opportunity: close ground
        // layouts over fields, then discover bridge needs in every newly seen
        // opaque instance. Selection may enqueue comparison methods, in which
        // case this same loop resumes and drains them normally.
        if driver.queue.is_empty() && driver.records.len() != closed_record_count {
            driver.close_records_over_fields(input.records);
            closed_record_count = driver.records.len();
        }
        if driver.queue.is_empty() {
            let mut candidates: Vec<_> = driver.records.iter().copied().collect();
            candidates.sort_by_cached_key(|(def, args)| instance_symbol(*def, args));
            for (def, args) in candidates {
                if !bridge_scanned_records.insert((def, args)) {
                    continue;
                }
                let Some(record) = input.records.get(&def).filter(|r| r.ffi.is_some()) else {
                    continue;
                };
                let fctx = FfiCtx {
                    records: input.records,
                    traits: input.traits.db,
                    generic_env: input.traits.env,
                    lang: &input.lang,
                    instance_symbol: &instance_symbol,
                };
                let ty = tcx.mk_record(def, args, Flexivity::Irrelevant);
                let mut decls = std::collections::BTreeMap::new();
                if fctx.rust_name(ty, &mut decls).is_ok() {
                    driver.cur_file = record.file;
                    driver.register_ffi_bridges(&decls, record.span, &mut ffi_trait_glue);
                }
            }
        }
        driver.queue.pop_front()
    } {
        // Instantiation looks up local *and* imported functions.
        let found = match locals.get(&inst.def) {
            Some(&func) => Ok(Some((func, input.ffi_imports.get(&inst.def)))),
            None => {
                let externs = input.externs.items;
                let imported = externs.map_or(Ok(None), |externs| externs.function(inst.def));
                imported.map(|f| f.map(|f| (&f.function, f.ffi_import.as_ref())))
            }
        };
        let Ok(Some((func, ffi_import))) = found else {
            // Neither a local definition nor an imported body/prototype: with
            // externs in play a silent skip would manufacture an undefined
            // symbol at link time, so report at the discovering call site. A
            // stale or incomplete dependency interface is the expected cause;
            // an item that failed to elaborate never reaches mono (the driver
            // stops on elaboration errors).
            let (file, span) = driver
                .origins
                .get(&inst)
                .copied()
                .unwrap_or((FileId::ROOT, None));
            driver.cur_file = file;
            let message = found.err().unwrap_or_else(|| {
                let path = input.defs.path(inst.def).display(input.resolver);
                format!(
                    "no body or prototype recorded for `{path}`: the definition is \
                     neither in this package nor in a loaded dependency interface \
                     (is a stale `.rri` being passed via `--extern`?)"
                )
            });
            driver.error(span, message);
            continue;
        };
        driver.cur_file = func.file;
        driver.inside_kernel = func.is_kernel;
        if func.is_kernel && func.is_regional {
            driver.error(func.span, "a kernel function cannot also be regional");
        }
        if func.is_kernel
            && (ffi_import.is_some()
                || input.transform_anchors.contains(&func.def)
                || input.lang.contains_key(&func.def)
                || input.trampolines.iter().any(|t| t.target == func.def))
        {
            driver.error(func.span, "a kernel function cannot be a host trampoline, foreign function, intrinsic anchor, or transform anchor");
        }
        driver.reported_arcs.clear();
        driver.cur_instance = Some((inst.def, inst.ty_args));
        driver.reported_params.clear();

        // The call that first demanded the instance is the site to correct.
        let (origin_file, origin_span) = driver
            .origins
            .get(&inst)
            .copied()
            .unwrap_or((func.file, func.span));
        driver.cur_file = origin_file;
        driver.check_sync_bounds(func.def, &func.generics, inst.ty_args, origin_span);
        driver.cur_file = func.file;

        // Bind this instance's generics, then ground the signature and lower the
        // body into the MIR.
        let mut subst = if inst.atomic {
            driver.check_liftable_body(func);
            Subst::atomic()
        } else {
            Subst::default()
        };
        for ((_, gid), &ty) in func.generics.iter().zip(inst.ty_args.iter()) {
            subst.insert(*gid, ty);
            // Call-boundary check: a generic used at a `[flex]` position must be
            // instantiated with a regional record (only regional records can be
            // flex). Value/shared records and scalars are rejected.
            if func.regional_generics.contains(gid) && !is_regional_arg(ty) {
                driver.error(
                    func.span,
                    "a `[flex]` type parameter requires a regional record, but this \
                     instantiation supplied a non-regional (value/shared) type"
                        .to_string(),
                );
            }
        }
        let params: Vec<mir::Param<'tcx>> = func
            .params
            .iter()
            .map(|(name, var, written)| {
                let ty = driver.ground.ty(*written, &subst);
                driver.note_records(ty);
                driver.check_arc_inners(ty, func.span);
                driver.check_arc_members_as_written(*written, &subst, func.span);
                if !func.is_kernel {
                    driver.reject_kernel_escape(ty, func.span, "a host function parameter");
                }
                mir::Param {
                    name: *name,
                    var: *var,
                    ty,
                }
            })
            .collect();
        let return_ty = driver.ground.ty(func.return_ty, &subst);
        driver.note_records(return_ty);
        if func.is_kernel {
            for ty in params.iter().map(|p| p.ty).chain([return_ty]) {
                if let Some(reason) = crate::semi::ty_eval::kernel_type_rejection(ty) {
                    driver.error(
                        func.span,
                        format!("invalid specialized kernel signature: {reason}"),
                    );
                }
            }
        }
        driver.check_arc_inners(return_ty, func.span);
        driver.check_arc_members_as_written(func.return_ty, &subst, func.span);
        if !func.is_kernel {
            driver.reject_kernel_escape(return_ty, func.span, "a host function result");
        }
        let body = func.body.as_ref().map(|b| driver.lower_ref(b, &subst));

        let symbol = driver.instance_symbol(inst);

        // An `#[ffi(import)]` instance (local or imported — a polyffi texture
        // inside a shipped body compiles in the consumer's pipeline): render
        // its boundary wrapper texture and register the import trampoline.
        // The function itself stays a bodyless declaration under `symbol`
        // (emitted below as usual).
        if let Some(fimport) = ffi_import {
            let fctx = FfiCtx {
                records: input.records,
                traits: input.traits.db,
                generic_env: input.traits.env,
                lang: &input.lang,
                instance_symbol: &instance_symbol,
            };
            let mut decls: std::collections::BTreeMap<String, WrapperDecl<'tcx>> =
                std::collections::BTreeMap::new();
            let mut wrapper_params = Vec::new();
            let mut ok = true;
            // Spelled from the declared types too: a `Nat` the signature
            // names is the borrowed raw handle, a generic instantiated at
            // `Nat` the owned one (`ffi_render::raw_rcgmp_handle`).
            for (p, &(_, _, declared)) in params.iter().zip(&func.params) {
                let name = input.resolver.resolve(p.name).to_owned();
                let ident = ffi_render::rust_ident(&name);
                let rust_ty = fctx.boundary_rust_name(declared, p.ty, &mut decls);
                match (ident, rust_ty) {
                    (Ok(ident), Ok(rust_ty)) => {
                        let rcgmp_handle = ffi_render::raw_rcgmp_handle(declared, p.ty);
                        wrapper_params.push(WrapperParam {
                            ident,
                            rust_ty,
                            rcgmp_handle,
                        });
                    }
                    (ident, rust_ty) => {
                        for err in [ident.err(), rust_ty.err()].into_iter().flatten() {
                            driver.error(
                                fimport.span,
                                format!("`#[ffi(import)]` parameter `{name}`: {err}"),
                            );
                        }
                        ok = false;
                    }
                }
            }
            let ret = match *return_ty.kind() {
                TyKind::Unit => None,
                _ => match fctx.boundary_rust_name(func.return_ty, return_ty, &mut decls) {
                    Ok(r) => Some(r),
                    Err(err) => {
                        driver.error(fimport.span, format!("`#[ffi(import)]` return type: {err}"));
                        ok = false;
                        None
                    }
                },
            };
            if ok {
                let param_tys: Vec<Ty<'tcx>> = params.iter().map(|p| p.ty).collect();
                let trivial = fctx.classify_trivial(&param_tys, return_ty);
                let ret_direct =
                    matches!(*return_ty.kind(), TyKind::Unit) || fctx.integer_like(return_ty);
                // `[:T:]` placeholders in the body substitute to the
                // instance's Rust spellings. Each argument is rendered under
                // its own binder's bounds: a signature that promises
                // `T: PartialEq` must bridge that capability even when no
                // bounded container in the signature mentions it.
                let mut placeholders: FxHashMap<&str, String> = FxHashMap::default();
                for ((gname, gid), &ty) in func.generics.iter().zip(inst.ty_args.iter()) {
                    if let Ok(rendered) = fctx.rust_name_for_generic(ty, *gid, &mut decls) {
                        placeholders.insert(input.resolver.resolve(*gname), rendered);
                    }
                }
                let body_text = ffi_render::substitute_placeholders(&fimport.body, &placeholders);
                // File ids are one space (externs remap at declaration), so
                // the per-file prelude pairing holds across both tables.
                let preludes: Vec<&str> = input
                    .ffi_preludes
                    .iter()
                    .chain(input.externs.ffi_preludes)
                    .filter(|p| p.file == fimport.file)
                    .map(|p| p.body.as_str())
                    .collect();
                let boundary_name = format!("{}_ffi", driver.symbols.resolve(&symbol.0));
                let texture = ffi_render::import_texture(
                    &preludes,
                    &decls,
                    &boundary_name,
                    &wrapper_params,
                    ret.as_deref(),
                    trivial,
                    ret_direct,
                    &body_text,
                );
                let boundary = mir::Symbol(driver.symbols.get_or_intern(&boundary_name));
                ffi_imports_out.push(mir::FfiImport {
                    release_bindings: decls
                        .values()
                        .map(|decl| {
                            mir::Symbol(driver.symbols.get_or_intern(decl.release_symbol()))
                        })
                        .collect(),
                    symbol,
                    boundary,
                    texture,
                });
                import_trampolines.push(mir::Trampoline {
                    export: boundary,
                    abi: "C".to_owned(),
                    target: symbol,
                    import: true,
                    span: None,
                    file: FileId::ROOT,
                });
                // A capability introduced by the signature's own binders has
                // no bounded container instance behind it, so the record scan
                // never sees it: this texture is the only site that can
                // demand its entries, and therefore must define them.
                driver.register_ffi_bridges(&decls, fimport.span, &mut ffi_trait_glue);
                for (sym, decl) in decls {
                    glue.entry(sym)
                        .and_modify(|old| old.needs.union(decl.needs))
                        .or_insert(decl);
                }
            }
        }

        driver.report_ungrounded(func.span);
        functions.push(mir::Function {
            symbol,
            transform_anchor: input.transform_anchors.contains(&func.def),
            inline: func.inline,
            cold: func.cold,
            visibility: func.visibility,
            // The package of an imported function and its other consumers can
            // define it too.
            mono_exported: match input.declares(func.def) {
                true => exports.contains(&func.def),
                false => {
                    func.visibility == crate::surface::Visibility::Private
                        && super::interface::ships_body(func)
                }
            },
            is_regional: func.is_regional,
            is_kernel: func.is_kernel,
            params,
            return_ty,
            body,
            file: func.file,
            span: func.span,
        });
    }

    // Reject inline-recursive record *instances* before resolving layouts: a
    // `[value]` record stored inside itself through a chain of inline members
    // has no finite layout (the LLVM conversion would recurse forever). Semi
    // rejects the def-level cycles it can see; grounding can create new ones
    // through generics (`[value] Wrap<T> { x: T }` instantiated at a value
    // record that contains `Wrap` back), so the closed instance set is walked
    // here with every member substituted.
    driver.reject_infinite_value_recursion();

    // Resolve the discovered record instances to symbols. Collect the keys first
    // so the interner can be borrowed mutably while we map them.
    let record_keys: Vec<(DefId, &'tcx [Ty<'tcx>])> = driver.records.iter().copied().collect();
    // Call-boundary regional check for records: a `[field] T` link requires `T`
    // regional, so a record instance must supply a regional type for each such
    // generic parameter.
    for &(def, args) in &record_keys {
        let Some(record) = input.records.get(&def) else {
            continue;
        };
        driver.cur_file = record.file;
        for &gid in &record.regional_generics {
            let Some(pos) = record.ty_params.iter().position(|(_, g)| *g == gid) else {
                continue;
            };
            if matches!(args.get(pos), Some(&ty) if !is_regional_arg(ty)) {
                driver.error(
                    record.span,
                    "a `[field]` link requires a regional record, but this record was \
                     instantiated at a non-regional (value/shared) type"
                        .to_string(),
                );
            }
        }
    }
    let mut records: Vec<mir::RecordInstance<'tcx>> = Vec::with_capacity(record_keys.len());
    for (def, args) in record_keys {
        let symbol = driver.symbol_of(def, args);
        // Layout is capability-independent, so canonicalize the coloring.
        let ty = tcx.mk_record(def, args, Flexivity::Irrelevant);
        // An opaque `#[ffi]` instance: render its identity string and drop
        // hook, and emit the hook's texture.
        if let Some(record) = input.records.get(&def).filter(|r| r.ffi.is_some()) {
            let fctx = FfiCtx {
                records: input.records,
                traits: input.traits.db,
                generic_env: input.traits.env,
                lang: &input.lang,
                instance_symbol: &instance_symbol,
            };
            let mut decls: std::collections::BTreeMap<String, WrapperDecl<'tcx>> =
                std::collections::BTreeMap::new();
            let layout = match fctx.rust_name(ty, &mut decls) {
                Ok(rust_name) => {
                    let hook_name = format!("{}_ffi_drop", driver.symbols.resolve(&symbol.0));
                    let texture = ffi_render::drop_texture(&decls, &hook_name, &rust_name);
                    let layout = mir::RecordLayout::Opaque {
                        rust_name: mir::Symbol(driver.symbols.get_or_intern(&rust_name)),
                        drop_hook: mir::Symbol(driver.symbols.get_or_intern(&hook_name)),
                    };
                    ffi_textures.push(mir::FfiTexture {
                        release_bindings: decls
                            .values()
                            .map(|decl| {
                                mir::Symbol(driver.symbols.get_or_intern(decl.release_symbol()))
                            })
                            .collect(),
                        anchor: symbol,
                        texture,
                    });
                    for (sym, decl) in decls {
                        glue.entry(sym)
                            .and_modify(|old| old.needs.union(decl.needs))
                            .or_insert(decl);
                    }
                    layout
                }
                Err(err) => {
                    driver.cur_file = record.file;
                    driver.error(
                        record.span,
                        format!(
                            "cannot instantiate the `#[ffi]` record at this type \
                             argument: {err}"
                        ),
                    );
                    mir::RecordLayout::Compound(crate::surface::CtorForm::Unit, &[])
                }
            };
            records.push(mir::RecordInstance {
                symbol,
                ty,
                default_cap: DefaultCap::Shared,
                repr_fixed: false,
                placement: None,
                launch: None,
                layout,
            });
            continue;
        }
        // A record whose definition is missing (it failed to elaborate) gets an
        // empty value layout so lowering still has a well-formed instance.
        let (default_cap, layout) = match input.records.get(&def) {
            Some(record) => resolve_layout(
                &driver.ground,
                record,
                args,
                input.resolver,
                &driver.mangler,
                &mut driver.symbols,
            ),
            None => (
                DefaultCap::Value,
                mir::RecordLayout::Compound(crate::surface::CtorForm::Unit, &[]),
            ),
        };
        // `#[repr(fixed)]` is carried straight from the collected record; a
        // missing definition (elaboration failure) is treated as non-fixed.
        let repr_fixed = input
            .records
            .get(&def)
            .is_some_and(|record| record.repr_fixed);
        records.push(mir::RecordInstance {
            symbol,
            ty,
            default_cap,
            repr_fixed,
            launch: input.records.get(&def).and_then(|r| r.launch),
            placement: input
                .records
                .get(&def)
                .and_then(|r| r.placement.as_ref())
                .map(|p| tcx.alloc(p.clone()).as_str()),
            layout,
        });
    }

    // A vector's calling convention depends on the target features of both
    // sides, so it does not cross a trampoline.
    for t in input.trampolines {
        let crosses_vector = input
            .elaborated
            .iter()
            .find(|f| f.def == t.target)
            .is_some_and(|f| {
                f.params
                    .iter()
                    .map(|&(_, _, ty)| ty)
                    .chain([f.return_ty])
                    .any(|ty| matches!(ty.kind(), TyKind::Simd { .. }))
            });
        if crosses_vector {
            driver.error(t.span, "a vector cannot cross the FFI boundary");
        }
    }

    let mut trampolines: Vec<mir::Trampoline> = input
        .trampolines
        .iter()
        .map(|t| mir::Trampoline {
            export: mir::Symbol(driver.symbols.get_or_intern(&t.name)),
            abi: t.abi.clone(),
            target: driver.symbol_of(t.target, tcx.intern_tys(&t.ty_args)),
            import: false,
            span: t.span,
            file: t.file,
        })
        .collect();
    trampolines.extend(import_trampolines);

    // Reussir-side rc glue for every shared-record wrapper any texture
    // referenced. The wrapped instances were noted during rendering, so
    // their layouts are resolved above.
    let ffi_rc_glue: Vec<mir::FfiRcGlue<'tcx>> = glue
        .iter()
        .map(|(sym, decl)| mir::FfiRcGlue {
            ty: decl.ty,
            acquire: mir::Symbol(driver.symbols.get_or_intern(format!("{sym}_ffi_acquire"))),
            release: mir::Symbol(driver.symbols.get_or_intern(decl.release_symbol())),
        })
        .collect();

    // Deterministic output: sort by mangled text.
    functions.sort_by_cached_key(|f| driver.symbols.resolve(&f.symbol.0));
    records.sort_by_cached_key(|r| driver.symbols.resolve(&r.symbol.0));
    ffi_imports_out.sort_by_cached_key(|f| driver.symbols.resolve(&f.symbol.0).to_owned());
    ffi_textures.sort_by_cached_key(|t| driver.symbols.resolve(&t.anchor.0).to_owned());

    // Imported bodies' `GlobalStr` tokens must resolve in the program's
    // table. Tokens are content-addressed, so a literal both sides use is
    // one entry.
    let mut string_literals = input.strings.clone();
    let mut seen_strings: FxHashSet<StringToken> =
        string_literals.iter().map(|(token, _)| *token).collect();
    for (token, text) in input.externs.strings {
        if seen_strings.insert(*token) {
            string_literals.push((*token, text.clone()));
        }
    }
    string_literals.sort_by_key(|(token, _)| token.words());

    functions.extend(std::mem::take(&mut driver.synthetic_fns));
    driver.report_ungrounded(None);
    for error in (input.externs.items.iter()).flat_map(|externs| externs.take_errors()) {
        driver.cur_file = FileId::ROOT;
        driver.error(None, error);
    }
    let Driver {
        symbols, reports, ..
    } = driver;
    (
        mir::Program {
            drop_order: input.drop_order,
            functions,
            records,
            trampolines,
            string_literals,
            transform_scripts: input.transform_scripts.to_vec(),
            ffi_imports: ffi_imports_out,
            ffi_textures,
            ffi_rc_glue,
            ffi_trait_glue: ffi_trait_glue.into_values().collect(),
            symbols,
        },
        reports,
    )
}

/// Resolve a record instance to its ground layout: the field types with the
/// instance's generics substituted away (variants expanded), plus the
/// default capability that selects the lowering. Variant names are interned into
/// `symbols` (the program's symbol table).
fn resolve_layout<'tcx>(
    ground: &Grounding<'_, 'tcx>,
    record: &Record<'tcx>,
    args: &'tcx [Ty<'tcx>],
    resolver: &dyn Resolver<TokenKey>,
    mangler: &Mangler<'_>,
    symbols: &mut Rodeo,
) -> (DefaultCap, mir::RecordLayout<'tcx>) {
    let tcx = ground.tcx;
    let mut subst = Subst::default();
    for ((_, gid), &ty) in record.ty_params.iter().zip(args.iter()) {
        subst.insert(*gid, ty);
    }
    let layout = match record.fields.as_ref() {
        Some(RecordFields::Named(fields)) => {
            let members: Vec<mir::Member<'tcx>> = fields
                .iter()
                .map(|(name, ty, is_mut, _)| mir::Member {
                    ty: ground.ty(*ty, &subst),
                    is_field: *is_mut,
                    name: Some(mir::Symbol(symbols.get_or_intern(resolver.resolve(*name)))),
                })
                .collect();
            mir::RecordLayout::Compound(
                crate::surface::CtorForm::Named(()),
                tcx.alloc_slice(&members),
            )
        }
        Some(RecordFields::Unnamed(fields)) => {
            let members: Vec<mir::Member<'tcx>> = fields
                .iter()
                .map(|(ty, is_mut, _)| mir::Member {
                    ty: ground.ty(*ty, &subst),
                    is_field: *is_mut,
                    name: None,
                })
                .collect();
            mir::RecordLayout::Compound(crate::surface::CtorForm::Tuple, tcx.alloc_slice(&members))
        }
        Some(RecordFields::Variants(variants)) => {
            let vdefs: Vec<mir::VariantDef<'tcx>> = variants
                .iter()
                .map(|v| {
                    let fields: Vec<Ty<'tcx>> =
                        v.fields.iter().map(|&t| ground.ty(t, &subst)).collect();
                    let name = resolver.resolve(v.name);
                    let symbol = mangler.mangle_variant(record.def, name, args);
                    mir::VariantDef {
                        form: v.form.map_names(|names| {
                            let names = names
                                .iter()
                                .map(|&n| mir::Symbol(symbols.get_or_intern(resolver.resolve(n))))
                                .collect::<Vec<_>>();
                            tcx.alloc_slice(&names)
                        }),
                        name: mir::Symbol(symbols.get_or_intern(name)),
                        symbol: mir::Symbol(symbols.get_or_intern(&symbol)),
                        fields: tcx.intern_tys(&fields),
                    }
                })
                .collect();
            mir::RecordLayout::Variant(tcx.alloc_slice(&vdefs))
        }
        // Opaque instances are resolved by the caller (they need the FFI
        // rendering context); a record that failed field population
        // elaborates with no fields. Both get an empty compound so lowering
        // still has a well-formed layout.
        Some(RecordFields::Unit | RecordFields::Opaque) | None => {
            mir::RecordLayout::Compound(crate::surface::CtorForm::Unit, &[])
        }
    };
    (record.default_cap, layout)
}

/// The maximum type-argument nesting depth monomorphization will instantiate
/// before treating the chain as non-terminating — in the spirit of rustc's
/// `recursion_limit`. Deep but finite generic nesting stays well under it; the
/// unbounded type growth of polymorphic recursion blows straight past it.
const RECURSION_LIMIT: usize = 128;

/// The structural nesting depth of a ground type: `1` for a scalar, one more
/// than its deepest argument for a constructor. Polymorphic recursion grows this
/// without bound (each `f<T>` → `f<Wrap<T>>` step adds a level), which is what
/// the recursion-limit guard in [`Driver::enqueue`] watches.
fn ty_depth(ty: Ty<'_>) -> usize {
    match *ty.kind() {
        TyKind::Nullable(inner) => 1 + ty_depth(inner),
        TyKind::Cell { elem: inner, .. } => 1 + ty_depth(inner),
        TyKind::Arc(inner) | TyKind::ConstSeq(inner) => 1 + ty_depth(inner),
        TyKind::Ptr { space, .. } => 1 + ty_depth(space),
        TyKind::DevArray {
            elem, placement, ..
        } => 1 + ty_depth(elem).max(ty_depth(placement)),
        TyKind::Future(ps) | TyKind::Tuple(ps) => {
            1 + ps.iter().map(|&p| ty_depth(p)).max().unwrap_or(0)
        }
        TyKind::Array { elem, .. } | TyKind::Tensor { elem, .. } => 1 + ty_depth(elem),
        TyKind::Record { args, .. } => 1 + args.iter().map(|&a| ty_depth(a)).max().unwrap_or(0),
        TyKind::Closure { params, ret } => {
            1 + params
                .iter()
                .copied()
                .chain(std::iter::once(ret))
                .map(ty_depth)
                .max()
                .unwrap_or(0)
        }
        TyKind::Token
        | TyKind::DefaultPlacement
        | TyKind::GenericAddrSpace
        | TyKind::Simd { .. }
        | TyKind::Int(_)
        | TyKind::BigInt(_)
        | TyKind::Fp(_)
        | TyKind::Bool
        | TyKind::Str
        | TyKind::Char
        | TyKind::Unit
        | TyKind::Bottom
        | TyKind::Generic(_)
        | TyKind::Assoc { .. }
        | TyKind::Hole(_) => 1,
    }
}

/// The surface spelling of an integer type, for diagnostics.
fn int_ty_name(ty: IntTy) -> String {
    match ty {
        IntTy::Signed(w) => format!("i{w}"),
        IntTy::Unsigned(w) => format!("u{w}"),
    }
}

/// The surface spelling of a float type, for diagnostics.
fn scalar_ty_name(ty: Ty<'_>) -> String {
    match *ty.kind() {
        TyKind::Int(int) => int_ty_name(int),
        TyKind::Fp(fp) => fp_ty_name(fp),
        TyKind::Bool => "bool".into(),
        TyKind::Char => "char".into(),
        _ => unreachable!("guarded to scalars by the caller"),
    }
}

fn fp_ty_name(ty: FpTy) -> String {
    match ty {
        FpTy::Ieee(w) => format!("f{w}"),
        FpTy::BFloat16 => "bfloat16".to_string(),
    }
}

/// Whether a ground type argument is a regional record. Only regional records
/// carry a `Regional`/`Flex`/`Rigid` capability; value/shared records are
/// `Irrelevant` and scalars carry none.
fn is_regional_arg(ty: Ty<'_>) -> bool {
    matches!(
        ty.flexivity(),
        Some(Flexivity::Regional | Flexivity::Flex | Flexivity::Rigid)
    )
}

/// [`SyncEnv`] over mono state: capabilities and members from the elaborated
/// record table. A type is ground, or it is a type of `instance` before the
/// substitution.
struct MonoSyncEnv<'a, 'tcx> {
    ground: &'a Grounding<'a, 'tcx>,
    record_defs: &'a Records<'a, 'tcx>,
    resolver: &'a dyn Resolver<TokenKey>,
    /// The declared bounds of each generic.
    bounds: crate::semi::traits::ParamEnv<'a>,
    /// The substitution of the instance in check. `None` if each type in
    /// check is ground.
    instance: Option<&'a Subst<'tcx>>,
}

impl<'tcx> SyncEnv<'tcx> for MonoSyncEnv<'_, 'tcx> {
    fn default_cap(&self, def: DefId) -> Option<DefaultCap> {
        self.record_defs.get(&def).map(|r| r.default_cap)
    }

    fn members(&self, def: DefId, args: &'tcx [Ty<'tcx>]) -> Option<Vec<(String, Ty<'tcx>)>> {
        let rec = self.record_defs.get(&def)?;
        let fields = rec.fields.as_ref()?;
        let subst: Subst<'tcx> = rec
            .ty_params
            .iter()
            .map(|(_, g)| *g)
            .zip(args.iter().copied())
            .collect();
        // The arguments can have type parameters of the instance in check,
        // so the member types are not grounded here.
        let member = |t: Ty<'tcx>| {
            self.ground
                .written(self.bounds, subst_ty(self.ground.tcx, t, &subst))
        };
        Some(match fields {
            RecordFields::Named(fs) => fs
                .iter()
                .map(|(n, t, _, _)| (self.resolver.resolve(*n).to_owned(), member(*t)))
                .collect(),
            RecordFields::Unnamed(fs) => fs
                .iter()
                .enumerate()
                .map(|(i, (t, _, _))| (i.to_string(), member(*t)))
                .collect(),
            RecordFields::Variants(vs) => vs
                .iter()
                .flat_map(|v| {
                    let vname = self.resolver.resolve(v.name);
                    v.fields
                        .iter()
                        .enumerate()
                        .map(move |(i, t)| (format!("{vname}.{i}"), *t))
                })
                .map(|(label, t)| (label, member(t)))
                .collect(),
            // The foreign payload is invisible; `foreign` refutes before
            // members are ever consulted.
            RecordFields::Unit | RecordFields::Opaque => Vec::new(),
        })
    }

    fn record_name(&self, def: DefId) -> Option<String> {
        let record = self.record_defs.get(&def)?;
        Some(self.resolver.resolve(record.name).to_owned())
    }

    fn ground(&self, ty: Ty<'tcx>) -> Option<Ty<'tcx>> {
        self.instance.map(|subst| self.ground.ty(ty, subst))
    }

    fn foreign(&self, def: DefId) -> bool {
        self.record_defs.get(&def).is_some_and(|r| r.ffi.is_some())
    }
}

/// Mutable worklist + lowering state.
struct Driver<'a, 'tcx> {
    tcx: &'a TyCtxt<'tcx>,
    /// Grounds each type an instance mentions.
    ground: Grounding<'a, 'tcx>,
    /// Symbol resolution for diagnostics (member labels in `Sync` witnesses).
    resolver: &'a dyn Resolver<TokenKey>,
    /// Path display for diagnostics (instance names, trait-call reports).
    defs: &'a DefTable<'a>,
    /// The trait tables `TraitCall` resolution selects against.
    traits: MonoTraits<'a, 'tcx>,
    mangler: Mangler<'a>,
    /// Interner for every mangled symbol; moved into the final `mir::Program`.
    symbols: Rodeo,
    queue: VecDeque<Instance<'tcx>>,
    /// Function instances already enqueued (so each is emitted once).
    seen: FxHashSet<Instance<'tcx>>,
    /// Where each instance was first demanded — the discovering call's file
    /// and span — so an instantiation target with no recorded body or
    /// prototype reports at its call site.
    origins: FxHashMap<Instance<'tcx>, (FileId, Option<Span>)>,
    /// Ground record instances whose layout is needed (keyed flex-independently),
    /// in the order of discovery. A type hashes by its address, so the order of
    /// a hash set, and thus the order of the errors, is not constant.
    records: IndexSet<(DefId, &'tcx [Ty<'tcx>]), FxBuildHasher>,
    /// Record definitions (for their default capability) — the deferred `Arc`
    /// inner check needs to tell a `[shared]` record from the rest.
    record_defs: &'a Records<'a, 'tcx>,
    /// `Arc` types already reported by the deferred inner check; cleared per
    /// function instance so an offending instantiation reports once, not once
    /// per mention in the body.
    reported_arcs: FxHashSet<Ty<'tcx>>,
    /// The `Sync` trait: the built-in one, and the `#[lang("sync")]`
    /// declaration that stands for it when `core` is loaded.
    sync_traits: [Option<crate::semi::traits::TraitId>; 2],
    /// Record instances whose `Sync` bounds are checked.
    sync_checked_records: FxHashSet<(DefId, &'tcx [Ty<'tcx>])>,
    /// The function instance in work, for diagnostics.
    cur_instance: Option<(DefId, &'tcx [Ty<'tcx>])>,
    /// The type parameters and associated types that the `Arc` check of
    /// generic code reported for the instance in work: one report tells the
    /// repair of each.
    reported_params: FxHashSet<Ty<'tcx>>,
    reports: Vec<Report>,
    /// The declaration file of the item currently being instantiated; stamped
    /// onto reports so multi-file diagnostics point into the right source.
    cur_file: FileId,
    /// Source of fresh [`mir::ExprId`] anchors for every lowered node. A single
    /// counter across the whole program: one semi expr may lower into many MIR
    /// exprs (once per instantiation), so semi ids are not reused.
    ids: mir::ExprIdGen,
    /// The `#[lang]` bindings ([`MonoInput::lang`]).
    lang: &'a FxHashMap<DefId, crate::semi::lang::LangItem>,
    /// Synthesized three-way comparisons (`Ord::cmp` over a scalar), one
    /// per scalar type; see [`Driver::three_way_call`].
    synthetic_cmps: FxHashMap<Ty<'tcx>, mir::Symbol>,
    /// Comparison-bridge entries already attempted, by entry name. An import
    /// texture and the ground record scan can demand the same entry, so the
    /// set records *attempts*, not successes: a rejected bridge is diagnosed
    /// once rather than once per site that wanted it.
    bridge_attempts: FxHashSet<String>,
    synthetic_fns: Vec<mir::Function<'tcx>>,
    inside_kernel: bool,
    kernel_functions: FxHashSet<DefId>,
    /// The built-in integer methods that have atomic instances.
    lifted: LiftedMethods<'a, 'tcx>,
    externs: Option<&'a ExternItems<'a, 'tcx>>,
}

/// A built-in operator applied to its lowered operands.
#[derive(Clone, Copy)]
enum Operation<'tcx> {
    Arith(hir::ArithOp, &'tcx [mir::Expr<'tcx>; 2]),
    Negate(&'tcx [mir::Expr<'tcx>; 1]),
    Not(&'tcx [mir::Expr<'tcx>; 1]),
}

impl<'tcx> Operation<'tcx> {
    /// The `core::simd` function that applies the operator to each lane.
    fn lanewise(self) -> Option<crate::intrinsic::SimdFn> {
        use crate::intrinsic::SimdFn;
        use hir::ArithOp;
        Some(match self {
            Operation::Arith(ArithOp::Add, _) => SimdFn::Add,
            Operation::Arith(ArithOp::Sub, _) => SimdFn::Sub,
            Operation::Arith(ArithOp::Mul, _) => SimdFn::Mul,
            Operation::Arith(ArithOp::Div, _) => SimdFn::Div,
            Operation::Arith(ArithOp::Mod, _) => SimdFn::Rem,
            Operation::Arith(ArithOp::BitAnd, _) => SimdFn::And,
            Operation::Arith(ArithOp::BitOr, _) => SimdFn::Or,
            Operation::Arith(ArithOp::BitXor, _) => SimdFn::Xor,
            Operation::Arith(ArithOp::Shl, _) => SimdFn::Shl,
            Operation::Arith(ArithOp::Shr, _) => SimdFn::Shr,
            Operation::Arith(ArithOp::And | ArithOp::Or, _) => return None,
            Operation::Negate(_) => SimdFn::Neg,
            Operation::Not(_) => SimdFn::Not,
        })
    }

    fn operands(self) -> &'tcx [mir::Expr<'tcx>] {
        match self {
            Operation::Arith(_, operands) => operands,
            Operation::Negate(operand) | Operation::Not(operand) => operand,
        }
    }

    /// The MIR node of the operation, whose result type is `ty`. On a
    /// vector it is the lanewise `core::simd` function of the same meaning.
    fn node(self, ty: Ty<'tcx>) -> mir::ExprKind<'tcx> {
        use mir::ExprKind as M;
        if let (TyKind::Simd { .. }, Some(func)) = (ty.kind(), self.lanewise()) {
            return M::Intrinsic {
                op: crate::intrinsic::IntrinsicOp::Simd { func },
                args: self.operands(),
            };
        }
        match self {
            Operation::Arith(op, [l, r]) => M::Arith(l, op, r),
            Operation::Negate([e]) => M::Negate(e),
            Operation::Not([e]) => M::Not(e),
        }
    }
}

/// What a [`hir::ExprKind::TraitCall`] resolves to at instance time.
enum TraitCallTarget<'tcx> {
    /// An impl method body: an ordinary call.
    Call {
        target: DefId,
        ty_args: &'tcx [Ty<'tcx>],
        regional: bool,
    },
    /// A method-less compiler impl of a comparison trait: the boolean
    /// comparison lowers straight to the intrinsic.
    Intrinsic(CmpOp),
    /// A method-less compiler impl of an operator trait in `core::ops`: the
    /// call is the built-in operation of the method.
    Operator(crate::semi::lang::OperatorMethod),
    /// `Ord::cmp` over a scalar: a synthesized three-way comparison
    /// returning `Ordering`.
    ThreeWay,
}

impl<'a, 'tcx> Driver<'a, 'tcx> {
    /// Intern a mangled instance symbol (deduping so a callee and its definition
    /// share one [`mir::Symbol`]).
    fn symbol_of(&mut self, def: DefId, ty_args: &'tcx [Ty<'tcx>]) -> mir::Symbol {
        mir::Symbol(
            self.symbols
                .get_or_intern(self.mangler.mangle_instance(def, ty_args)),
        )
    }

    /// The symbol of a function instance, plain or lifted.
    fn instance_symbol(&mut self, inst: Instance<'tcx>) -> mir::Symbol {
        if !inst.atomic {
            return self.symbol_of(inst.def, inst.ty_args);
        }
        mir::Symbol(
            self.symbols
                .get_or_intern(self.mangler.mangle_lifted_instance(inst.def, inst.ty_args)),
        )
    }

    /// Record a ground record instance (for layout) and return its symbol.
    fn record_symbol(&mut self, def: DefId, args: &'tcx [Ty<'tcx>]) -> mir::Symbol {
        self.records.insert((def, args));
        self.symbol_of(def, args)
    }

    /// A synthesized MIR node (no source span; ids from the program-wide
    /// counter like every lowered node).
    fn synth_node(&mut self, kind: mir::ExprKind<'tcx>, ty: Ty<'tcx>) -> mir::Expr<'tcx> {
        mir::Expr {
            id: self.ids.fresh(),
            kind,
            ty,
            span: None,
        }
    }

    /// Select one ground comparison method and enqueue its concrete body or
    /// prototype. Bridge synthesis uses the same judgment as an ordinary
    /// `TraitCall`, so implementations loaded from dependency interfaces work
    /// without a second instance mechanism.
    fn comparison_callee(
        &mut self,
        item: crate::semi::lang::LangItem,
        method_name: &str,
        ty: Ty<'tcx>,
        span: Option<Span>,
    ) -> Option<(mir::Symbol, Ty<'tcx>, TokenKey)> {
        let (trait_def, method, ret, name) = {
            let Some(db) = self.traits.db else {
                self.error(span, "comparison-bound PolyFFI requires trait metadata");
                return None;
            };
            let Some((&trait_def, _)) = self.lang.iter().find(|(_, found)| **found == item) else {
                self.error(
                    span,
                    format!(
                        "comparison-bound PolyFFI requires the `#[lang(\"{}\")]` trait",
                        item.name()
                    ),
                );
                return None;
            };
            let Some(tid) = db.trait_by_def(trait_def) else {
                self.error(
                    span,
                    "comparison lang item is absent from the trait database",
                );
                return None;
            };
            let tdef = db.trait_def(tid);
            let Some((method, sig)) = tdef
                .methods
                .iter()
                .enumerate()
                .find(|(_, sig)| self.resolver.try_resolve(sig.name) == Some(method_name))
            else {
                self.error(
                    span,
                    format!(
                        "comparison lang trait `#[lang(\"{}\")]` does not define `{method_name}`",
                        item.name()
                    ),
                );
                return None;
            };
            let mut subst = Subst::default();
            subst.insert(tdef.self_param, ty);
            (
                trait_def,
                method as u32,
                self.ground.ty(sig.ret, &subst),
                sig.name,
            )
        };
        match self.resolve_trait_call(trait_def, method, self.tcx.intern_tys(&[ty]), span)? {
            TraitCallTarget::Call {
                target,
                ty_args,
                regional: false,
            } => {
                self.enqueue(target, ty_args, false, span);
                Some((self.symbol_of(target, ty_args), ret, name))
            }
            _ => {
                self.error(
                    span,
                    format!(
                        "a PolyFFI comparison bridge for a shared record requires a \
                         non-regional implementation of `{method_name}`"
                    ),
                );
                None
            }
        }
    }

    /// Validate a marker-only ground bound (currently `Eq`) before Rust source
    /// is emitted, producing a Reussir diagnostic instead of deferring failure
    /// to an `OrdBridge is not implemented` rustc message.
    fn require_comparison_trait(
        &mut self,
        item: crate::semi::lang::LangItem,
        ty: Ty<'tcx>,
        span: Option<Span>,
    ) -> bool {
        use crate::semi::traits::{Obligation, SelectCtxt, SelectError, TraitRef};
        let Some(db) = self.traits.db else {
            self.error(span, "comparison-bound PolyFFI requires trait metadata");
            return false;
        };
        let Some((&trait_def, _)) = self.lang.iter().find(|(_, found)| **found == item) else {
            self.error(
                span,
                format!(
                    "comparison-bound PolyFFI requires the `#[lang(\"{}\")]` trait",
                    item.name()
                ),
            );
            return false;
        };
        let Some(tid) = db.trait_by_def(trait_def) else {
            self.error(
                span,
                "comparison lang item is absent from the trait database",
            );
            return false;
        };
        let goal = Obligation::Trait(TraitRef {
            trait_id: tid,
            args: vec![ty],
        });
        match SelectCtxt::new(db, self.tcx, &[]).select(&goal) {
            Ok(_) => true,
            Err(error) => {
                let record = match *ty.kind() {
                    TyKind::Record { def, .. } => {
                        self.defs.path(def).display(self.resolver).to_string()
                    }
                    _ => format!("{ty:?}"),
                };
                let required = self.defs.path(trait_def).display(self.resolver);
                let reason = match error {
                    SelectError::NoImpl(_) => "has no applicable implementation",
                    SelectError::DepthLimit(_) => "overflowed trait selection",
                };
                self.error(
                    span,
                    format!(
                        "cannot synthesize a Rust FFI comparison bridge for `{record}`: \
                         required Reussir trait `{required}` {reason}"
                    ),
                );
                false
            }
        }
    }

    fn bridge_call(
        &mut self,
        callee: mir::Symbol,
        arg_ty: Ty<'tcx>,
        ret: Ty<'tcx>,
    ) -> mir::Expr<'tcx> {
        let lhs = self.synth_node(mir::ExprKind::Var(hir::VarId(0)), arg_ty);
        let rhs = self.synth_node(mir::ExprKind::Var(hir::VarId(1)), arg_ty);
        let args = self.tcx.alloc_slice(&[lhs, rhs]);
        self.synth_node(
            mir::ExprKind::Call {
                callee,
                args,
                regional: false,
            },
            ret,
        )
    }

    fn bridge_const(&mut self, value: i8, ty: Ty<'tcx>) -> mir::Expr<'tcx> {
        let value = self.tcx.alloc(literal::Integer::from(value));
        self.synth_node(mir::ExprKind::ConstInt(value), ty)
    }

    fn push_bridge_adapter(
        &mut self,
        symbol: mir::Symbol,
        name: TokenKey,
        ty: Ty<'tcx>,
        ret: Ty<'tcx>,
        body: mir::Expr<'tcx>,
    ) {
        let param = |var| mir::Param { name, var, ty };
        self.synthetic_fns.push(mir::Function {
            symbol,
            transform_anchor: false,
            inline: None,
            cold: false,
            visibility: crate::surface::Visibility::Private,
            mono_exported: false,
            is_regional: false,
            is_kernel: false,
            params: vec![param(hir::VarId(0)), param(hir::VarId(1))],
            return_ty: ret,
            body: Some(self.tcx.alloc(body)),
            file: self.cur_file,
            span: None,
        });
    }

    fn synthesize_eq_bridge(
        &mut self,
        base: &str,
        ty: Ty<'tcx>,
        span: Option<Span>,
        out: &mut std::collections::BTreeMap<String, mir::FfiTraitGlue<'tcx>>,
    ) {
        let entry_name = format!("{base}_ffi_eq");
        if !self.bridge_attempts.insert(entry_name.clone()) {
            return;
        }
        let Some((callee, method_ret, name)) =
            self.comparison_callee(crate::semi::lang::LangItem::PartialEq, "eq", ty, span)
        else {
            return;
        };
        if !matches!(*method_ret.kind(), TyKind::Bool) {
            self.error(span, "`PartialEq::eq` must return `bool`");
            return;
        }
        let ret = self.tcx.mk_int(IntTy::Unsigned(8));
        let call = self.bridge_call(callee, ty, method_ret);
        let one = self.bridge_const(1, ret);
        let zero = self.bridge_const(0, ret);
        let body = self.synth_node(
            mir::ExprKind::If(
                self.tcx.alloc(call),
                self.tcx.alloc(one),
                self.tcx.alloc(zero),
            ),
            ret,
        );
        let adapter = mir::Symbol(self.symbols.get_or_intern(format!("{base}_ffi_eq_adapter")));
        self.push_bridge_adapter(adapter, name, ty, ret, body);
        let entry = mir::Symbol(self.symbols.get_or_intern(&entry_name));
        out.insert(
            entry_name,
            mir::FfiTraitGlue {
                ty,
                ret,
                entry,
                target: adapter,
            },
        );
    }

    /// Convert `core::cmp::Ordering` to the stable Rust-facing `i32` ABI
    /// code. Variant names, not source tag order, define the mapping. The
    /// code is 32 bits wide on purpose: a sub-32-bit integer return relies
    /// on a caller/callee extension convention that differs between ABIs
    /// (standard AAPCS64 leaves the high bits to the caller; Apple's arm64
    /// ABI requires the callee to extend, and rustc's declarations assume
    /// it), while a 32-bit value crosses every C ABI without extension.
    fn synthesize_cmp_bridge(
        &mut self,
        base: &str,
        ty: Ty<'tcx>,
        span: Option<Span>,
        out: &mut std::collections::BTreeMap<String, mir::FfiTraitGlue<'tcx>>,
    ) {
        let entry_name = format!("{base}_ffi_cmp");
        if !self.bridge_attempts.insert(entry_name.clone()) {
            return;
        }
        let Some((callee, ordering, name)) =
            self.comparison_callee(crate::semi::lang::LangItem::Ord, "cmp", ty, span)
        else {
            return;
        };
        let TyKind::Record { def, args, .. } = *ordering.kind() else {
            self.error(span, "`Ord::cmp` must return `core`'s `Ordering`");
            return;
        };
        let Some(RecordFields::Variants(variants)) =
            self.record_defs.get(&def).and_then(|r| r.fields.as_ref())
        else {
            self.error(span, "`Ord::cmp` must return `core`'s `Ordering`");
            return;
        };
        let codes: Option<Vec<i8>> = variants
            .iter()
            .map(|variant| match self.resolver.try_resolve(variant.name) {
                Some("Less") => Some(-1),
                Some("Equal") => Some(0),
                Some("Greater") => Some(1),
                _ => None,
            })
            .collect();
        let Some(codes) = codes.filter(|codes| codes.len() == 3) else {
            self.error(
                span,
                "`Ordering` must have exactly `Less`, `Equal`, and `Greater` variants",
            );
            return;
        };
        self.record_symbol(def, args);
        let ret = self.tcx.mk_int(IntTy::Signed(32));
        let call = self.bridge_call(callee, ty, ordering);
        let arms: Vec<mir::DecisionTree<'tcx>> = codes
            .into_iter()
            .map(|code| {
                let body = self.bridge_const(code, ret);
                mir::DecisionTree::Leaf {
                    body: self.tcx.alloc(body),
                    bindings: &[],
                }
            })
            .collect();
        let tree = mir::DecisionTree::Switch {
            scrutinee: &[],
            cases: mir::SwitchCases::Ctor(self.tcx.alloc_slice(&arms)),
        };
        let body = self.synth_node(mir::ExprKind::Match(self.tcx.alloc(call), tree), ret);
        let adapter = mir::Symbol(
            self.symbols
                .get_or_intern(format!("{base}_ffi_cmp_adapter")),
        );
        self.push_bridge_adapter(adapter, name, ty, ret, body);
        let entry = mir::Symbol(self.symbols.get_or_intern(&entry_name));
        out.insert(
            entry_name,
            mir::FfiTraitGlue {
                ty,
                ret,
                entry,
                target: adapter,
            },
        );
    }

    /// Reussir exposes partial-order predicates rather than `partial_cmp`.
    /// Classify them inside one semantic adapter so Rust crosses the boundary
    /// once; `2` is the stable ABI code for incomparable values (`None`).
    fn synthesize_partial_cmp_bridge(
        &mut self,
        base: &str,
        ty: Ty<'tcx>,
        span: Option<Span>,
        out: &mut std::collections::BTreeMap<String, mir::FfiTraitGlue<'tcx>>,
    ) {
        let entry_name = format!("{base}_ffi_partial_cmp");
        if !self.bridge_attempts.insert(entry_name.clone()) {
            return;
        }
        let Some((eq, eq_ret, name)) =
            self.comparison_callee(crate::semi::lang::LangItem::PartialEq, "eq", ty, span)
        else {
            return;
        };
        let Some((lt, lt_ret, _)) =
            self.comparison_callee(crate::semi::lang::LangItem::PartialOrd, "lt", ty, span)
        else {
            return;
        };
        let Some((gt, gt_ret, _)) =
            self.comparison_callee(crate::semi::lang::LangItem::PartialOrd, "gt", ty, span)
        else {
            return;
        };
        if [eq_ret, lt_ret, gt_ret]
            .into_iter()
            .any(|ret| !matches!(*ret.kind(), TyKind::Bool))
        {
            self.error(span, "comparison predicate methods must return `bool`");
            return;
        }
        let ret = self.tcx.mk_int(IntTy::Signed(32));
        let gt_call = self.bridge_call(gt, ty, gt_ret);
        let greater = self.bridge_const(1, ret);
        let unordered = self.bridge_const(2, ret);
        let gt_body = self.synth_node(
            mir::ExprKind::If(
                self.tcx.alloc(gt_call),
                self.tcx.alloc(greater),
                self.tcx.alloc(unordered),
            ),
            ret,
        );
        let lt_call = self.bridge_call(lt, ty, lt_ret);
        let less = self.bridge_const(-1, ret);
        let lt_body = self.synth_node(
            mir::ExprKind::If(
                self.tcx.alloc(lt_call),
                self.tcx.alloc(less),
                self.tcx.alloc(gt_body),
            ),
            ret,
        );
        let eq_call = self.bridge_call(eq, ty, eq_ret);
        let equal = self.bridge_const(0, ret);
        let body = self.synth_node(
            mir::ExprKind::If(
                self.tcx.alloc(eq_call),
                self.tcx.alloc(equal),
                self.tcx.alloc(lt_body),
            ),
            ret,
        );
        let adapter = mir::Symbol(
            self.symbols
                .get_or_intern(format!("{base}_ffi_partial_cmp_adapter")),
        );
        self.push_bridge_adapter(adapter, name, ty, ret, body);
        let entry = mir::Symbol(self.symbols.get_or_intern(&entry_name));
        out.insert(
            entry_name,
            mir::FfiTraitGlue {
                ty,
                ret,
                entry,
                target: adapter,
            },
        );
    }

    fn register_ffi_bridges(
        &mut self,
        decls: &std::collections::BTreeMap<String, WrapperDecl<'tcx>>,
        span: Option<Span>,
        out: &mut std::collections::BTreeMap<String, mir::FfiTraitGlue<'tcx>>,
    ) {
        for (base, decl) in decls {
            // `Eq` carries no method to synthesize, so it has no entry of its
            // own to dedup on; give it a marker key in the same set.
            if decl.needs.eq() && self.bridge_attempts.insert(format!("{base}_ffi_eq_marker")) {
                self.require_comparison_trait(crate::semi::lang::LangItem::Eq, decl.ty, span);
            }
            if decl.needs.partial_eq() {
                self.synthesize_eq_bridge(base, decl.ty, span, out);
            }
            if decl.needs.partial_ord() && !decl.needs.ord() {
                self.synthesize_partial_cmp_bridge(base, decl.ty, span, out);
            }
            if decl.needs.ord() {
                self.synthesize_cmp_bridge(base, decl.ty, span, out);
            }
        }
    }

    /// The symbol of the synthesized three-way comparison for `scalar` —
    /// the body `Ord::cmp` would have if scalar impls could carry one:
    /// `fn(a: S, b: S) -> Ordering { if a < b { Less } else if a == b { Equal } else { Greater } }`.
    /// Synthesized once per scalar, `Private` (every package emits its own
    /// internal copy), and registered like any lowered function.
    fn three_way_call(
        &mut self,
        scalar: Ty<'tcx>,
        trait_def: DefId,
        method: u32,
        span: Option<Span>,
    ) -> Option<mir::Symbol> {
        if let Some(&sym) = self.synthetic_cmps.get(&scalar) {
            return Some(sym);
        }
        // Ground the method's return type — `Ordering` — exactly as the
        // call site does, and resolve its variants by name.
        let (ret, mname_key) = {
            let db = self
                .traits
                .db
                .expect("the trait call resolved through this db");
            let tid = db.trait_by_def(trait_def).expect("resolved just before");
            let tdef = db.trait_def(tid);
            let sig = &tdef.methods[method as usize];
            let mut sig_subst = Subst::default();
            sig_subst.insert(tdef.self_param, scalar);
            (self.ground.ty(sig.ret, &sig_subst), sig.name)
        };
        let TyKind::Record { def, args, .. } = *ret.kind() else {
            self.error(span, "`cmp` must return `core`'s `Ordering`");
            return None;
        };
        let variants = match self.record_defs.get(&def).and_then(|r| r.fields.as_ref()) {
            Some(RecordFields::Variants(variants)) => variants,
            _ => {
                self.error(span, "`cmp` must return `core`'s `Ordering`");
                return None;
            }
        };
        let variant_of = |name: &str| -> Option<usize> {
            variants
                .iter()
                .position(|v| self.resolver.try_resolve(v.name) == Some(name))
        };
        let (Some(less), Some(equal), Some(greater)) = (
            variant_of("Less"),
            variant_of("Equal"),
            variant_of("Greater"),
        ) else {
            self.error(
                span,
                "`cmp` must return `core`'s `Ordering` (with variants `Less`, `Equal`, `Greater`)",
            );
            return None;
        };
        let record = self.record_symbol(def, args);
        let name = format!("reussir.ord_cmp.{}", scalar_ty_name(scalar));
        let callee = mir::Symbol(self.symbols.get_or_intern(&name));

        let bool_ty = self.tcx.mk_bool();
        let var =
            |slf: &mut Self, i: u32| slf.synth_node(mir::ExprKind::Var(hir::VarId(i)), scalar);
        let cmp = |slf: &mut Self, op: CmpOp| {
            let l = var(slf, 0);
            let r = var(slf, 1);
            let kind = mir::ExprKind::Cmp(slf.tcx.alloc(l), op, slf.tcx.alloc(r));
            slf.synth_node(kind, bool_ty)
        };
        let ctor = |slf: &mut Self, variant: usize| {
            let kind = mir::ExprKind::Variant {
                record,
                variant,
                args: &[],
            };
            slf.synth_node(kind, ret)
        };
        let lt = cmp(self, CmpOp::Lt);
        let eq = cmp(self, CmpOp::Eq);
        let less = ctor(self, less);
        let equal = ctor(self, equal);
        let greater = ctor(self, greater);
        let inner_kind = mir::ExprKind::If(
            self.tcx.alloc(eq),
            self.tcx.alloc(equal),
            self.tcx.alloc(greater),
        );
        let inner = self.synth_node(inner_kind, ret);
        let outer_kind = mir::ExprKind::If(
            self.tcx.alloc(lt),
            self.tcx.alloc(less),
            self.tcx.alloc(inner),
        );
        let body = self.synth_node(outer_kind, ret);

        let param = |i: u32| mir::Param {
            name: mname_key,
            var: hir::VarId(i),
            ty: scalar,
        };
        self.synthetic_fns.push(mir::Function {
            symbol: callee,
            transform_anchor: false,
            inline: None,
            cold: false,
            visibility: crate::surface::Visibility::Private,
            mono_exported: false,
            is_regional: false,
            is_kernel: false,
            params: vec![param(0), param(1)],
            return_ty: ret,
            body: Some(self.tcx.alloc(body)),
            file: FileId::ROOT,
            span: None,
        });
        self.synthetic_cmps.insert(scalar, callee);
        Some(callee)
    }

    /// Push an `Error` diagnostic.
    fn error(&mut self, span: Option<Span>, message: impl Into<String>) {
        self.reports.push(Report {
            severity: Severity::Error,
            message: message.into(),
            span,
            file: self.cur_file,
            related: Vec::new(),
        });
    }

    /// Resolve a `TraitCall` at instance time: the substitution grounded
    /// `Self`, so coherence names the unique impl. Returns the impl method
    /// and its full instantiation — the impl's own generics (derived by the
    /// one-way matcher inside selection) followed by the method's own
    /// arguments (the grounded tail of the `TraitCall`'s `ty_args`).
    ///
    /// This is the selection judgment of `semi/traits/select.rs` re-run with
    /// an empty assumption environment (everything is ground here), driving
    /// one rewrite:
    ///
    /// ```text
    ///   ground(τ̄)    ∅; D ⊢ T⟨τ̄₀⟩ ⇓ Impl(I, θᾱ, _)    I.methods(m) = f
    ///  ────────────────────────────────────────────────────────────────
    ///   TraitCall{T, m, τ̄}(ē)  ⟶  Call f⟨θᾱ ++ τ̄₁‥⟩(ē)
    /// ```
    ///
    /// Every other outcome — no trait tables, an unknown trait, `⊥`, or `↯`
    /// — is a spanned report and the call lowers to poison.
    fn resolve_trait_call(
        &mut self,
        trait_def: DefId,
        method: u32,
        ty_args: &'tcx [Ty<'tcx>],
        span: Option<Span>,
    ) -> Option<TraitCallTarget<'tcx>> {
        use crate::semi::traits::{Evidence, Obligation, SelectCtxt, SelectError, TraitRef};
        let path = |defs: &DefTable, def: DefId| defs.path(def).display(self.resolver);
        let Some(db) = self.traits.db else {
            let shown = path(self.defs, trait_def);
            self.error(
                span,
                format!(
                    "cannot resolve a call through trait `{shown}`: this input \
                     carries no trait tables"
                ),
            );
            return None;
        };
        let Some(tid) = db.trait_by_def(trait_def) else {
            let shown = path(self.defs, trait_def);
            self.error(span, format!("unknown trait `{shown}` in a trait call"));
            return None;
        };
        let goal = Obligation::Trait(TraitRef {
            trait_id: tid,
            args: vec![ty_args[0]],
        });
        // Every type is ground here, so the assumption environment is empty.
        let outcome = SelectCtxt::new(db, self.tcx, &[]).select(&goal);
        let tdef = db.trait_def(tid);
        let shown = path(self.defs, tdef.def);
        let mname = self
            .resolver
            .try_resolve(tdef.methods[method as usize].name)
            .unwrap_or("?")
            .to_string();
        let regional = tdef.methods[method as usize].is_regional;
        match outcome {
            Ok(Evidence::Impl { impl_id, args, .. }) => {
                let imp = db.impl_def(impl_id);
                let Some(&target) = imp.methods.get(method as usize) else {
                    // A method-less impl of an operator trait is the builtin
                    // form — `core`'s source-declared scalar impls and the
                    // compiler's no-`core` fallback twins alike: the call
                    // lowers intrinsically instead of dispatching.
                    let operator = match self.lang.get(&tdef.def) {
                        Some(crate::semi::lang::LangItem::Operator(op)) => Some(*op),
                        _ => crate::semi::lang::OperatorTrait::of_builtin(tid),
                    };
                    if let Some(op) = operator {
                        return match op.method(&mname) {
                            Some(method) => Some(TraitCallTarget::Operator(method)),
                            None => {
                                self.error(
                                    span,
                                    format!("`{mname}` is not the method of an operator"),
                                );
                                None
                            }
                        };
                    }
                    if self
                        .lang
                        .get(&tdef.def)
                        .is_some_and(|item| item.is_cmp_trait())
                    {
                        match mname.as_str() {
                            "eq" => return Some(TraitCallTarget::Intrinsic(CmpOp::Eq)),
                            "lt" => return Some(TraitCallTarget::Intrinsic(CmpOp::Lt)),
                            "le" => return Some(TraitCallTarget::Intrinsic(CmpOp::Le)),
                            "gt" => return Some(TraitCallTarget::Intrinsic(CmpOp::Gt)),
                            "ge" => return Some(TraitCallTarget::Intrinsic(CmpOp::Ge)),
                            "cmp" => return Some(TraitCallTarget::ThreeWay),
                            _ => {}
                        }
                    }
                    self.error(
                        span,
                        format!("the selected `impl {shown}` does not define method `{mname}`"),
                    );
                    return None;
                };
                let callee: Vec<Ty<'tcx>> = args
                    .into_iter()
                    .chain(ty_args[1..].iter().copied())
                    .collect();
                Some(TraitCallTarget::Call {
                    target,
                    ty_args: self.tcx.alloc_slice(&callee),
                    regional,
                })
            }
            Ok(_) => unreachable!("without assumptions only an impl proves a bound"),
            Err(SelectError::NoImpl(inner)) => {
                let inner_trait = path(self.defs, db.trait_def(inner.trait_id).def);
                self.error(
                    span,
                    format!(
                        "no implementation of `{shown}` applies in this instantiation: \
                         `{inner_trait}` is not implemented for the required type",
                    ),
                );
                None
            }
            Err(SelectError::DepthLimit(_)) => {
                self.error(
                    span,
                    format!("overflow selecting an `impl {shown}` for this instantiation"),
                );
                None
            }
        }
    }

    /// The value a `TraitConst` takes: the one the impl selected for the
    /// ground `self_ty` defines ([`TraitDb::assoc_const_value`]). A failed
    /// lookup is reported and yields `None`.
    ///
    /// [`TraitDb::assoc_const_value`]: crate::semi::traits::TraitDb::assoc_const_value
    fn resolve_trait_const(
        &mut self,
        trait_def: DefId,
        name: TokenKey,
        self_ty: Ty<'tcx>,
        span: Option<Span>,
    ) -> Option<crate::semi::const_eval::ConstValue<'tcx>> {
        use crate::semi::traits::{AssocError, SelectError};
        let shown = self.defs.path(trait_def).display(self.resolver);
        let cname = self.resolver.try_resolve(name).unwrap_or("?").to_string();
        let Some(db) = self.traits.db else {
            self.error(
                span,
                format!("cannot resolve `{shown}::{cname}`: this input carries no trait tables"),
            );
            return None;
        };
        let Some(tid) = db.trait_by_def(trait_def) else {
            self.error(
                span,
                format!("unknown trait `{shown}` in an associated const"),
            );
            return None;
        };
        let message = match db.assoc_const_value(self.tcx, tid, self_ty, name) {
            Ok(value) => return Some(value),
            Err(AssocError::Undeclared) => {
                format!("trait `{shown}` declares no associated const `{cname}`")
            }
            Err(AssocError::Select(SelectError::NoImpl(_))) => format!(
                "no implementation of `{shown}` applies in this instantiation, so \
                 `{cname}` has no value"
            ),
            Err(AssocError::Select(SelectError::DepthLimit(_))) => {
                format!("overflow selecting an `impl {shown}` for this instantiation")
            }
        };
        self.error(span, message);
        None
    }

    /// Report the associated type no impl decided while the current
    /// instance was grounded, if there is one.
    fn report_ungrounded(&mut self, span: Option<Span>) {
        use crate::semi::traits::{AssocError, SelectError};
        let Some((assoc, error)) = self.ground.take_failure() else {
            return;
        };
        let TyKind::Assoc {
            trait_def, name, ..
        } = *assoc.kind()
        else {
            unreachable!("only an associated type fails to ground")
        };
        let shown = self.defs.path(trait_def).display(self.resolver);
        let name = self.resolver.try_resolve(name).unwrap_or("?").to_string();
        let message = match error {
            AssocError::Undeclared => {
                format!("cannot resolve `{shown}::{name}`: its trait declaration is missing")
            }
            AssocError::Select(SelectError::NoImpl(_)) => format!(
                "no implementation of `{shown}` applies in this instantiation, so \
                 `{name}` names no type"
            ),
            AssocError::Select(SelectError::DepthLimit(_)) => {
                format!("overflow selecting an `impl {shown}` for this instantiation")
            }
        };
        self.error(span, message);
    }

    /// A lifted method's body may mention built-in integers only where the
    /// atomic coloring maps them structurally (see [`Ty::is_liftable`]): an
    /// integer stored in a record, closure, array or cell would keep its
    /// plain count beside the atomic one.
    fn check_liftable_body(&mut self, func: &Function<'tcx>) {
        let Some(body) = func.body.as_ref() else {
            return;
        };
        let mut offending = None;
        for_each_expr(body, &mut |e| {
            if offending.is_none() && e.ty.mentions_bigint(false) && !e.ty.is_liftable() {
                offending = Some(e.ty);
            }
        });
        if let Some(ty) = offending {
            let path = self.defs.path(func.def).display(self.resolver);
            self.error(
                func.span,
                format!(
                    "`{path}` cannot be lifted onto an `Arc` integer: its body uses \
                     a built-in integer inside `{ty:?}`"
                ),
            );
        }
    }

    /// Enqueue a function instance if it has not been seen, recording the
    /// demanding site (`span` in [`cur_file`](Self::cur_file)) for the
    /// missing-definition diagnostic.
    fn enqueue(&mut self, def: DefId, ty_args: &'tcx [Ty<'tcx>], atomic: bool, span: Option<Span>) {
        let inst = Instance {
            def,
            ty_args,
            atomic,
        };
        if self.seen.insert(inst) {
            self.origins.insert(inst, (self.cur_file, span));
            // Bound the queue by type-argument depth. The queue is the only thing
            // that grows, and polymorphic recursion makes each instance one level
            // deeper than the last, so an unbounded chain trips this rather than
            // looping forever. Ground types of depth <= the limit over a finite
            // set of `DefId`s are a finite set, so this guarantees termination.
            let depth = ty_args.iter().map(|&t| ty_depth(t)).max().unwrap_or(0);
            if depth > RECURSION_LIMIT {
                let shown = self.defs.path(def).display(self.resolver);
                self.error(
                    span,
                    format!(
                        "type-argument nesting depth {depth} exceeds the recursion \
                         limit ({RECURSION_LIMIT}) while instantiating `{shown}`; this \
                         is almost certainly polymorphic recursion"
                    ),
                );
                return;
            }
            self.queue.push_back(inst);
        }
    }

    /// Report each argument of one binder that breaks a `Sync` bound of its
    /// generic. The elaborator solves a `Sync` goal that a generic blocks, so
    /// a ground instance is the first point that can decide the bound
    /// (*agentic-note*: design-thread-safety-s2-2).
    fn check_sync_bounds(
        &mut self,
        owner: DefId,
        generics: &[(TokenKey, crate::semi::ty::GenericId)],
        args: &[Ty<'tcx>],
        span: Option<Span>,
    ) {
        let (Some(db), Some(env)) = (self.traits.db, self.traits.env) else {
            return;
        };
        let sync_traits = self.sync_traits;
        for (&(name, gid), &ty) in generics.iter().zip(args) {
            let needs_sync = db.generic_bounds(env, gid).iter().any(|&bound| {
                sync_traits
                    .iter()
                    .flatten()
                    .any(|&sync| db.implies(bound, sync))
            });
            if !needs_sync {
                continue;
            }
            let env = self.sync_env(None);
            let SyncVerdict::NotSync(witness) = crate::semi::traits::sync::sync_verdict(&env, ty)
            else {
                continue;
            };
            let path = self.defs.path(owner).display(self.resolver);
            let name = self.resolver.resolve(name);
            self.error(
                span,
                format!(
                    "this instantiation of `{path}` binds `{name}` to a type that is \
                     not `Sync`: {}",
                    witness.describe()
                ),
            );
        }
    }

    /// Collect every record instance reachable from a ground type.
    fn note_records(&mut self, ty: Ty<'tcx>) {
        match *ty.kind() {
            TyKind::Record { def, args, .. } => {
                self.records.insert((def, args));
                for &arg in args {
                    self.note_records(arg);
                }
            }
            TyKind::Closure { params, ret } => {
                for &p in params {
                    self.note_records(p);
                }
                self.note_records(ret);
            }
            TyKind::Nullable(inner) => self.note_records(inner),
            TyKind::Cell { elem: inner, .. } => self.note_records(inner),
            TyKind::Arc(inner) | TyKind::ConstSeq(inner) => self.note_records(inner),
            TyKind::DevArray {
                elem, placement, ..
            } => {
                self.note_records(elem);
                self.note_records(placement);
            }
            TyKind::Future(ps) | TyKind::Tuple(ps) => ps.iter().for_each(|&p| self.note_records(p)),
            TyKind::Array { elem, .. } | TyKind::Tensor { elem, .. } => self.note_records(elem),
            _ => {}
        }
    }

    /// The deferred half of the `Arc` inner check (see the module docs):
    /// `ty_eval` lets a generic inner (`Arc<T>`) through, so a ground
    /// instantiation is the first point where an `Arc` of a non-box —
    /// `Arc<i32>`, `Arc<Cell<…>>` — can exist. Walk a substituted type and
    /// report every such `Arc`, once per type per function instance (see
    /// [`reported_arcs`](Self::reported_arcs)).
    fn check_arc_inners(&mut self, ty: Ty<'tcx>, span: Option<Span>) {
        if let Some(reason) = crate::semi::ty::scalable_storage_rejection(ty)
            && self.reported_arcs.insert(ty)
        {
            self.error(span, reason);
        }
        match *ty.kind() {
            TyKind::Tuple(fields) => {
                if !self.inside_kernel {
                    self.reject_kernel_escape(ty, span, "a host tuple");
                }
                for &field in fields {
                    if let Some(reason) = crate::semi::ty_eval::tuple_element_rejection(field)
                        && self.reported_arcs.insert(ty)
                    {
                        self.error(span, reason);
                    }
                    self.check_arc_inners(field, span);
                }
            }
            TyKind::DevArray {
                elem, placement, ..
            } => {
                if !crate::semi::ty_eval::device_element_supported(elem)
                    && self.reported_arcs.insert(ty)
                {
                    self.error(
                        span,
                        "this instantiation gives `DevArray` an unsupported scalar element type",
                    );
                }
                {
                    let p = placement;
                    let valid = match *p.kind() {
                        TyKind::DefaultPlacement => true,
                        TyKind::Record { def, args, .. } => {
                            args.is_empty()
                                && self
                                    .record_defs
                                    .get(&def)
                                    .is_some_and(|r| r.placement.is_some())
                        }
                        _ => false,
                    };
                    if !valid && self.reported_arcs.insert(ty) {
                        self.error(
                            span,
                            "this instantiation gives `DevArray` a non-placement type argument",
                        );
                    }
                    self.check_arc_inners(p, span);
                }
                self.check_arc_inners(elem, span);
            }
            TyKind::Arc(inner) => {
                let rejection = arc_inner_rejection(
                    |def| self.record_defs.get(&def).map(|r| r.default_cap),
                    inner,
                );
                if let Some(kind) = rejection {
                    if self.reported_arcs.insert(ty) {
                        self.error(
                            span,
                            format!(
                                "this instantiation grounds an `Arc` inner type that is not a \
                                 `[shared]` record, array, closure, or built-in integer ({kind})"
                            ),
                        );
                    }
                } else {
                    // The kind is admissible; the ground backstop for the
                    // structural half: every member must be `Sync`. Semi
                    // checks concrete annotations/ctors eagerly but defers
                    // anything a generic blocks — instantiation is where
                    // those ground.
                    let env = self.sync_env(None);
                    if let SyncVerdict::NotSync(w) = wf_arc(&env, inner)
                        && self.reported_arcs.insert(ty)
                    {
                        let note = self.sync_repair_note(&w);
                        self.error(
                            span,
                            format!(
                                "this instantiation grounds an `Arc` whose contents are not \
                                 `Sync`: {}{note}",
                                w.describe()
                            ),
                        );
                    }
                }
                self.check_arc_inners(inner, span);
            }
            TyKind::Record { args, .. } => {
                for &arg in args {
                    self.check_arc_inners(arg, span);
                }
            }
            TyKind::Closure { params, ret } => {
                for &p in params {
                    self.check_arc_inners(p, span);
                }
                self.check_arc_inners(ret, span);
            }
            TyKind::Nullable(inner) => {
                self.reject_kernel_escape(inner, span, "a nullable wrapper");
                self.check_arc_inners(inner, span);
            }
            TyKind::Cell { elem: inner, kind } => {
                self.reject_kernel_escape(inner, span, "a cell");
                // The ground half of the cell element bounds (see semi's
                // `report_cell_wf`): a generic element defers to this point.
                use crate::semi::ty::CellKind;
                use crate::semi::ty_eval::{
                    atomic_cell_element_rejection, lock_cell_slot_rejection,
                };
                match kind {
                    CellKind::Plain | CellKind::Exclusive => {}
                    CellKind::Atomic => {
                        if let Some(what) = atomic_cell_element_rejection(inner)
                            && self.reported_arcs.insert(ty)
                        {
                            self.error(
                                span,
                                format!(
                                    "this instantiation grounds an `Atomic` cell \
                                     whose element is {what}"
                                ),
                            );
                        }
                    }
                    CellKind::Mutex | CellKind::Flatlock | CellKind::Rwlock => {
                        let slot = lock_cell_slot_rejection(
                            |def| self.record_defs.get(&def).map(|r| r.default_cap),
                            inner,
                        );
                        if let Some(what) = slot {
                            if self.reported_arcs.insert(ty) {
                                self.error(
                                    span,
                                    format!(
                                        "this instantiation grounds a `{}` cell \
                                         whose element is {what}",
                                        kind.surface_name()
                                    ),
                                );
                            }
                        } else {
                            let env = self.sync_env(None);
                            if let SyncVerdict::NotSync(w) =
                                crate::semi::traits::sync::sync_verdict(&env, inner)
                                && self.reported_arcs.insert(ty)
                            {
                                let note = self.sync_repair_note(&w);
                                self.error(
                                    span,
                                    format!(
                                        "this instantiation grounds a `{}` cell whose \
                                         element is not `Sync`: {}{note}",
                                        kind.surface_name(),
                                        w.describe()
                                    ),
                                );
                            }
                        }
                    }
                }
                self.check_arc_inners(inner, span);
            }
            TyKind::Future(ps) => {
                if (ps.is_empty()
                    || ps
                        .iter()
                        .any(|&p| crate::semi::ty_eval::future_payload_rejection(p).is_some()))
                    && self.reported_arcs.insert(ty)
                {
                    self.error(span, "this instantiation grounds a Future that requires one or more Tensor payloads");
                }
                for &p in ps {
                    self.check_arc_inners(p, span);
                }
            }
            TyKind::Tensor { elem, .. } => {
                if crate::semi::ty_eval::tensor_element_rejection(elem).is_some()
                    && self.reported_arcs.insert(ty)
                {
                    self.error(span, "this instantiation grounds a tensor whose element must be a supported integer, floating-point, or bool scalar");
                }
                self.check_arc_inners(elem, span);
            }
            TyKind::ConstSeq(elem) => {
                // The ground backstop of `ty_eval`'s element check: a generic
                // element deferred to here.
                let sym = |key: TokenKey| self.resolver.try_resolve(key).unwrap_or("?").to_owned();
                if crate::semi::const_eval::const_ty_rejection(self.record_defs, &sym, elem)
                    .is_err()
                    && self.reported_arcs.insert(ty)
                {
                    self.error(span, "this instantiation grounds a `ConstSeq` whose element is not a constant type");
                }
            }
            TyKind::Array { elem, .. } => {
                self.reject_kernel_escape(elem, span, "a host array");
                if let Some(why) = crate::semi::ty_eval::array_element_rejection(
                    |def| self.record_defs.get(&def).map(|r| r.default_cap),
                    elem,
                ) && self.reported_arcs.insert(ty)
                {
                    self.error(
                        span,
                        format!(
                            "this instantiation grounds an array element type that is \
                             not supported ({why}); elements must be plain scalars or \
                             `[shared]` records"
                        ),
                    );
                }
                self.check_arc_inners(elem, span);
            }
            _ => {}
        }
    }

    fn sync_env<'s>(&'s self, instance: Option<&'s Subst<'tcx>>) -> MonoSyncEnv<'s, 'tcx> {
        MonoSyncEnv {
            ground: &self.ground,
            record_defs: self.record_defs,
            resolver: self.resolver,
            bounds: self.traits.env.unwrap_or(&[]),
            instance,
        }
    }

    fn ty_printer(&self) -> crate::semi::ctxt::TyPrinter<'_> {
        crate::semi::ctxt::TyPrinter {
            generics: self.traits.env.unwrap_or(&[]),
            resolver: self.resolver,
            defs: self.defs,
        }
    }

    /// The `Arc` check of generic code
    /// (*agentic-note*: design-thread-safety-s3-5). `ty` is a type of the
    /// instance in work before `subst`. Generic code reads a member below an
    /// `Arc` at the type that it writes: a member whose type is a type
    /// parameter or an associated type does not lift. Thus the ground type
    /// of such a member must be `Sync` as written.
    fn check_arc_members_as_written(
        &mut self,
        ty: Ty<'tcx>,
        subst: &Subst<'tcx>,
        span: Option<Span>,
    ) {
        let ty = self.ground.written(self.traits.env.unwrap_or(&[]), ty);
        let mut arcs = Vec::new();
        ty.walk(&mut |part| {
            if let TyKind::Arc(inner) = *part.kind()
                && inner.any(&mut |t| t.is_open())
            {
                arcs.push((part, inner));
            }
        });
        for (arc, inner) in arcs {
            let ground = self.ground.ty(arc, subst);
            let rejection = arc_inner_rejection(
                |def| self.record_defs.get(&def).map(|r| r.default_cap),
                ground.unwrap_arc().0,
            );
            // The ground check reports an inner that is not a box.
            if rejection.is_some() {
                continue;
            }
            let verdict = wf_arc(&self.sync_env(Some(subst)), inner);
            if let SyncVerdict::NotSync(witness) = verdict
                && self.reported_arcs.insert(ground)
                && witness
                    .param
                    .is_none_or(|param| self.reported_params.insert(param.written))
            {
                let message = self.arc_instance_message(arc, &witness);
                self.error(span, message);
            }
        }
    }

    /// The `Arc` check of generic code for the members that a pattern or a
    /// chain of projections reads. `ty` is the type of the scrutinee or of
    /// the base before `subst`. A declared `Arc` member that a read goes
    /// through has no expression of its type.
    fn check_arc_members_read(
        &mut self,
        ty: Ty<'tcx>,
        reads: &[MemberRead<'_>],
        subst: &Subst<'tcx>,
        span: Option<Span>,
    ) {
        if subst.is_empty() || !ty.any(&mut |t| t.is_open()) {
            return;
        }
        let mut arcs = Vec::new();
        for read in reads {
            self.collect_arc_on_path(ty, 0, read, &mut arcs);
        }
        for arc in arcs {
            self.check_arc_members_as_written(arc, subst, span);
        }
    }

    /// Collect the first `Arc` type that `read` goes through on its way from
    /// `ty`, the type at position `at` of the path. The check of an `Arc`
    /// type covers each member below it. A read that ends at an `Arc` member
    /// moves the member and does not go through it.
    fn collect_arc_on_path(
        &self,
        ty: Ty<'tcx>,
        at: usize,
        read: &MemberRead<'_>,
        arcs: &mut Vec<Ty<'tcx>>,
    ) {
        let (above, rest) = read.path.split_at(at);
        match (*ty.kind(), rest) {
            // A `Nullable` and its inner type are at the same path.
            (TyKind::Nullable(inner), _) => self.collect_arc_on_path(inner, at, read, arcs),
            (_, []) if !read.reads_box => {}
            (TyKind::Arc(_), _) if arcs.contains(&ty) => {}
            (TyKind::Arc(_), _) => arcs.push(ty),
            (_, []) => {}
            (_, [index, ..]) => {
                let variant = read
                    .arms
                    .iter()
                    .rev()
                    .find_map(|&(path, variant)| (path == above).then_some(variant));
                match self.member_as_written(ty, variant, *index as usize) {
                    Some(member) => self.collect_arc_on_path(member, at + 1, read, arcs),
                    // The way from here is not known: take each `Arc` type
                    // that the rest of the path can reach.
                    None => self.collect_member_arcs(ty, rest.len(), arcs),
                }
            }
        }
    }

    /// The type as written of member `index` of the tuple or record `ty`.
    /// `variant` is the variant that a pattern chose, if `ty` is an enum.
    fn member_as_written(
        &self,
        ty: Ty<'tcx>,
        variant: Option<usize>,
        index: usize,
    ) -> Option<Ty<'tcx>> {
        let (def, args) = match *ty.kind() {
            TyKind::Tuple(fields) => return fields.get(index).copied(),
            TyKind::Record { def, args, .. } => (def, args),
            _ => return None,
        };
        let record = self.record_defs.get(&def)?;
        let member = match record.fields.as_ref()? {
            RecordFields::Named(fields) => fields.get(index)?.1,
            RecordFields::Unnamed(fields) => fields.get(index)?.0,
            RecordFields::Variants(variants) => *variants.get(variant?)?.fields.get(index)?,
            RecordFields::Unit | RecordFields::Opaque => return None,
        };
        let subst: Subst<'tcx> = record
            .ty_params
            .iter()
            .map(|(_, generic)| *generic)
            .zip(args.iter().copied())
            .collect();
        let member = subst_ty(self.tcx, member, &subst);
        Some(self.ground.written(self.traits.env.unwrap_or(&[]), member))
    }

    /// Collect the first `Arc` type on each way from `ty` through at most
    /// `depth` declared members.
    fn collect_member_arcs(&self, ty: Ty<'tcx>, depth: usize, arcs: &mut Vec<Ty<'tcx>>) {
        match *ty.kind() {
            TyKind::Arc(_) => arcs.push(ty),
            TyKind::Nullable(inner) => self.collect_member_arcs(inner, depth, arcs),
            TyKind::Tuple(fields) if depth > 0 => {
                for &field in fields {
                    self.collect_member_arcs(field, depth - 1, arcs);
                }
            }
            TyKind::Record { def, args, .. } if depth > 0 => {
                let members = self.sync_env(None).members(def, args).unwrap_or_default();
                for (_, member) in members {
                    self.collect_member_arcs(member, depth - 1, arcs);
                }
            }
            // A type with no member, or a member below the last read.
            _ => {}
        }
    }

    /// `ty` with the box `leaf` in its `Arc` form, if `ty` is `leaf` below
    /// zero or more `Nullable`.
    fn arc_form(&self, ty: Ty<'tcx>, leaf: Ty<'tcx>) -> Option<Ty<'tcx>> {
        match *ty.kind() {
            _ if ty == leaf => Some(self.tcx.mk_arc(ty)),
            TyKind::Nullable(inner) => self
                .arc_form(inner, leaf)
                .map(|inner| self.tcx.mk_nullable(inner)),
            _ => None,
        }
    }

    /// The note line that tells the repair of a `!Sync` leaf, or nothing if
    /// no repair exists.
    fn sync_repair_note(&self, witness: &Witness<'tcx>) -> String {
        let printer = self.ty_printer();
        witness
            .repair(|ty| printer.ty_display(ty))
            .map_or_else(String::new, |repair| format!("\nnote: {repair}"))
    }

    /// The report of `arc`, an `Arc` of generic code that the instance in
    /// work makes ill-formed.
    fn arc_instance_message(&self, arc: Ty<'tcx>, witness: &Witness<'tcx>) -> String {
        let printer = self.ty_printer();
        let show = |ty| printer.ty_display(ty);
        let instance = self.cur_instance.map_or_else(String::new, |(def, args)| {
            let path = self.defs.path(def).display(self.resolver);
            let args: Vec<String> = args.iter().map(|&arg| show(arg)).collect();
            match args.as_slice() {
                [] => format!(" `{path}`"),
                args => format!(" `{path}<{}>`", args.join(", ")),
            }
        });
        let head =
            format!("the instantiation{instance} grounds an `Arc` whose contents are not `Sync`");
        let Some(param) = witness.param else {
            let note = self.sync_repair_note(witness);
            return format!("{head}: {}{note}", witness.describe());
        };
        let (member, below) = witness.path.split_at(param.depth);
        let (written, ground) = (show(param.written), show(param.ground));
        let reason = witness.reason_text();
        // The parameter itself is the leaf, or the leaf is a part of it.
        let boxed = matches!(
            witness.reason,
            NotSyncReason::NonAtomicBox | NotSyncReason::BigInt
        );
        let lifted = (boxed && below.is_empty())
            .then(|| self.arc_form(param.ground, witness.leaf))
            .flatten();
        let (leaf, note) = match (below, lifted, witness.repair(show)) {
            ([], Some(lifted), _) if witness.leaf == param.ground => (
                format!("it is {reason}"),
                format!("\nnote: use `{}` for `{written}`", show(lifted)),
            ),
            // The box is below the `Nullable` that the parameter is.
            ([], Some(lifted), _) => (
                format!("`{}` below it is {reason}", show(witness.leaf)),
                format!("\nnote: use `{}` for `{written}`", show(lifted)),
            ),
            ([], None, repair) => (
                format!("it is {reason}"),
                repair.map_or_else(String::new, |repair| format!("\nnote: {repair}")),
            ),
            (below, _, repair) => (
                format!("its member `{}` is {reason}", below.join(".")),
                repair.map_or_else(String::new, |repair| format!("\nnote: {repair}")),
            ),
        };
        format!(
            "{head}: member `{}` of `{}` has the type `{written}`, which does not lift in \
             generic code; here `{written}` is `{ground}`, and {leaf}{note}",
            member.join("."),
            show(arc),
        )
    }

    /// Collect the records reachable from a ground type, pushing each *newly*
    /// discovered instance onto `worklist` (and into [`records`](Self::records)).
    /// Used to close the record set over fields; bounds nesting depth like
    /// [`enqueue`](Self::enqueue) so polymorphic recursion through a field trips
    /// the limit rather than looping forever. `span` is the record that
    /// declares the member, in [`cur_file`](Self::cur_file).
    fn discover_records(
        &mut self,
        ty: Ty<'tcx>,
        span: Option<Span>,
        worklist: &mut Vec<(DefId, &'tcx [Ty<'tcx>])>,
    ) {
        match *ty.kind() {
            TyKind::Record { def, args, .. } => {
                if self.records.insert((def, args)) {
                    let depth = args.iter().map(|&t| ty_depth(t)).max().unwrap_or(0);
                    if depth > RECURSION_LIMIT {
                        let shown = self.defs.path(def).display(self.resolver);
                        self.error(
                            span,
                            format!(
                                "type-argument nesting depth {depth} exceeds the recursion \
                                 limit ({RECURSION_LIMIT}) while instantiating `{shown}`; this \
                                 is almost certainly polymorphic recursion through a record \
                                 member"
                            ),
                        );
                        return;
                    }
                    worklist.push((def, args));
                }
                for &arg in args {
                    self.discover_records(arg, span, worklist);
                }
            }
            TyKind::Closure { params, ret } => {
                for &p in params {
                    self.discover_records(p, span, worklist);
                }
                self.discover_records(ret, span, worklist);
            }
            TyKind::Nullable(inner) => self.discover_records(inner, span, worklist),
            TyKind::Cell { elem: inner, .. } => self.discover_records(inner, span, worklist),
            TyKind::Arc(inner) | TyKind::ConstSeq(inner) => {
                self.discover_records(inner, span, worklist)
            }
            TyKind::DevArray {
                elem, placement, ..
            } => {
                self.discover_records(elem, span, worklist);
                self.discover_records(placement, span, worklist);
            }
            TyKind::Future(ps) | TyKind::Tuple(ps) => ps
                .iter()
                .for_each(|&p| self.discover_records(p, span, worklist)),
            TyKind::Array { elem, .. } | TyKind::Tensor { elem, .. } => {
                self.discover_records(elem, span, worklist)
            }
            _ => {}
        }
    }

    /// Close [`records`](Self::records) over record fields: a record reachable
    /// only as another record's field (never in a signature) still needs its
    /// layout. Each instance's field types are substituted under its type
    /// arguments — mirroring [`resolve_layout`] — and the records they mention are
    /// added, to a fixed point.
    fn close_records_over_fields(&mut self, records: &Records<'_, 'tcx>) {
        // `pop` takes the last one, so the first record is last.
        let mut worklist: Vec<(DefId, &'tcx [Ty<'tcx>])> =
            self.records.iter().rev().copied().collect();
        while let Some((def, args)) = worklist.pop() {
            let Some(record) = records.get(&def) else {
                continue;
            };
            if self.sync_checked_records.insert((def, args)) {
                let file = std::mem::replace(&mut self.cur_file, record.file);
                self.check_sync_bounds(def, &record.ty_params, args, record.span);
                self.cur_file = file;
            }
            let mut subst = Subst::default();
            for ((_, gid), &ty) in record.ty_params.iter().zip(args.iter()) {
                subst.insert(*gid, ty);
            }
            let field_tys: Vec<Ty<'tcx>> = match record.fields.as_ref() {
                Some(RecordFields::Named(fields)) => {
                    fields.iter().map(|(_, ty, _, _)| *ty).collect()
                }
                Some(RecordFields::Unnamed(fields)) => {
                    fields.iter().map(|(ty, _, _)| *ty).collect()
                }
                Some(RecordFields::Variants(variants)) => variants
                    .iter()
                    .flat_map(|v| v.fields.iter().copied())
                    .collect(),
                Some(RecordFields::Unit | RecordFields::Opaque) | None => Vec::new(),
            };
            for field_ty in field_tys {
                let ground = self.ground.ty(field_ty, &subst);
                let file = std::mem::replace(&mut self.cur_file, record.file);
                self.discover_records(ground, record.span, &mut worklist);
                self.cur_file = file;
                // The member position is where an `Arc` can ground without
                // ever appearing in a signature or expression type: a direct
                // `Arc` slot is rejected at declaration, but one behind a
                // `Nullable`/`Cell` wrapper (`next: Nullable<Arc<T>>`) is
                // legal and semi's wf check blocks on the generic. This walk
                // is its only ground checkpoint.
                self.check_arc_inners(ground, record.span);
                self.reject_kernel_escape(ground, record.span, "a record member");
            }
        }
    }

    /// The instances stored *inline* in instance `(def, args)`'s layout:
    /// ground member heads that are `[value]`-capability records. Pointers
    /// (shared/regional records, `Arc`, `Nullable`, cells, arrays, closures)
    /// break an inline chain.
    fn inline_value_instances(
        &self,
        def: DefId,
        args: &'tcx [Ty<'tcx>],
    ) -> Vec<(DefId, &'tcx [Ty<'tcx>])> {
        let Some(record) = self.record_defs.get(&def) else {
            return Vec::new();
        };
        let mut subst = Subst::default();
        for ((_, gid), &ty) in record.ty_params.iter().zip(args.iter()) {
            subst.insert(*gid, ty);
        }
        let field_tys: Vec<Ty<'tcx>> = match record.fields.as_ref() {
            Some(RecordFields::Named(fields)) => fields.iter().map(|(_, ty, _, _)| *ty).collect(),
            Some(RecordFields::Unnamed(fields)) => fields.iter().map(|(ty, _, _)| *ty).collect(),
            Some(RecordFields::Variants(variants)) => variants
                .iter()
                .flat_map(|v| v.fields.iter().copied())
                .collect(),
            Some(RecordFields::Unit | RecordFields::Opaque) | None => Vec::new(),
        };
        let mut pending: Vec<_> = field_tys
            .into_iter()
            .map(|t| self.ground.ty(t, &subst))
            .collect();
        let mut instances = Vec::new();
        while let Some(ty) = pending.pop() {
            match *ty.kind() {
                TyKind::Tuple(fields) => pending.extend_from_slice(fields),
                TyKind::Record { def, args, .. }
                    if self
                        .record_defs
                        .get(&def)
                        .is_some_and(|r| r.default_cap == DefaultCap::Value) =>
                {
                    instances.push((def, args))
                }
                _ => {}
            }
        }
        instances
    }

    /// The ground half of the infinite-size check (see semi's
    /// `reject_infinite_value_recursion`): walk the closed record-instance
    /// set and report any `[value]` instance stored inline within itself.
    fn reject_infinite_value_recursion(&mut self) {
        type Key<'tcx> = (DefId, &'tcx [Ty<'tcx>]);
        // 1 = on the current DFS path, 2 = finished.
        let mut color: FxHashMap<Key<'tcx>, u8> = FxHashMap::default();
        let roots: Vec<Key<'tcx>> = self.records.iter().copied().collect();
        for root in roots {
            if color.contains_key(&root)
                || !self
                    .record_defs
                    .get(&root.0)
                    .is_some_and(|r| r.default_cap == DefaultCap::Value)
            {
                continue;
            }
            let mut stack: Vec<(Key<'tcx>, Vec<Key<'tcx>>)> =
                vec![(root, self.inline_value_instances(root.0, root.1))];
            color.insert(root, 1);
            while let Some((_, succs)) = stack.last_mut() {
                let Some(next) = succs.pop() else {
                    let (done, _) = stack.pop().expect("non-empty stack");
                    color.insert(done, 2);
                    continue;
                };
                match color.get(&next) {
                    Some(1) => {
                        let cycle: Vec<String> = stack
                            .iter()
                            .map(|(k, _)| k.0)
                            .skip_while(|&d| d != next.0)
                            .map(|d| self.resolver.resolve(self.record_defs[&d].name).to_owned())
                            .collect();
                        let span = self.record_defs[&next.0].span;
                        self.error(
                            span,
                            format!(
                                "this instantiation creates a recursive `[value]` \
                                 record of infinite size: `{}` is stored inline \
                                 within itself (through `{}`); break the cycle \
                                 with a boxed link",
                                cycle.first().cloned().unwrap_or_default(),
                                cycle.join("` → `"),
                            ),
                        );
                    }
                    Some(_) => {}
                    // The closure does not take the members of an instance
                    // over the recursion limit, so the walk stops there too.
                    None if !self.records.contains(&next) => {}
                    None => {
                        let succs = self.inline_value_instances(next.0, next.1);
                        color.insert(next, 1);
                        stack.push((next, succs));
                    }
                }
            }
        }
    }

    /// Ground a slice of type arguments and re-intern it.
    fn ground_args(&self, ty_args: &[Ty<'tcx>], subst: &Subst<'tcx>) -> &'tcx [Ty<'tcx>] {
        let grounded: Vec<Ty<'tcx>> = ty_args.iter().map(|&t| self.ground.ty(t, subst)).collect();
        self.tcx.intern_tys(&grounded)
    }

    /// Lower an expression and arena-allocate it, returning a shared reference.
    fn lower_ref(&mut self, e: &Expr<'tcx>, subst: &Subst<'tcx>) -> &'tcx mir::Expr<'tcx> {
        let lowered = self.lower_expr(e, subst);
        self.tcx.alloc(lowered)
    }

    /// Lower a list of expressions into an arena slice.
    fn lower_slice(&mut self, es: &[Expr<'tcx>], subst: &Subst<'tcx>) -> &'tcx [mir::Expr<'tcx>] {
        let lowered: Vec<mir::Expr<'tcx>> = es.iter().map(|e| self.lower_expr(e, subst)).collect();
        self.tcx.alloc_slice(&lowered)
    }

    /// Lower one Semi expression into a ground MIR expression.
    fn check_kernel_call(&mut self, target: DefId, result: Ty<'tcx>, span: Option<Span>) -> bool {
        let callee_kernel = match target.is_extern() {
            true => {
                let proto = self.externs.and_then(|externs| externs.proto(target));
                proto.is_some_and(|proto| proto.is_kernel)
            }
            false => self.kernel_functions.contains(&target),
        };
        if callee_kernel == self.inside_kernel {
            return true;
        }
        if callee_kernel && matches!(result.kind(), TyKind::Tensor { .. }) {
            return true;
        }
        self.error(
            span,
            if callee_kernel {
                "host code can only call a kernel function that returns Tensor"
            } else {
                "cannot call a host function from a kernel"
            },
        );
        false
    }

    fn lower_expr(&mut self, e: &Expr<'tcx>, subst: &Subst<'tcx>) -> mir::Expr<'tcx> {
        let ty = self.ground.ty(e.ty, subst);
        if self.inside_kernel {
            let allowed = matches!(
                e.kind,
                ExprKind::Var(_)
                    | ExprKind::Seq(_)
                    | ExprKind::Tuple(_)
                    | ExprKind::Proj(..)
                    | ExprKind::Let { .. }
                    | ExprKind::While { .. }
                    | ExprKind::If(..)
                    | ExprKind::Match(..)
                    | ExprKind::Async(_)
                    | ExprKind::TensorOp { .. }
                    | ExprKind::FuncCall { .. }
                    | ExprKind::TraitCall { .. }
                    | ExprKind::TraitConst { .. }
                    | ExprKind::ConstInt(_)
                    | ExprKind::ConstFloat(_)
                    | ExprKind::ConstBool(_)
                    | ExprKind::Arith(..)
                    | ExprKind::Cmp(..)
                    | ExprKind::Negate(_)
                    | ExprKind::Not(_)
                    | ExprKind::Poison
            );
            let allowed =
                allowed && !matches!(e.kind, ExprKind::TensorOp { op, .. } if !op.is_kernel());
            if !allowed {
                self.error(e.span, "host operations are not allowed in a kernel");
                return mir::Expr {
                    id: self.ids.fresh(),
                    kind: mir::ExprKind::Poison,
                    ty,
                    span: e.span,
                };
            }
            if let Some(reason) = crate::semi::ty_eval::kernel_type_rejection(ty) {
                self.error(
                    e.span,
                    format!("invalid specialized kernel value: {reason}"),
                );
            }
        }
        self.note_records(ty);
        self.check_arc_inners(ty, e.span);
        self.check_arc_members_as_written(e.ty, subst, e.span);
        let kind = self.lower_kind(&e.kind, subst, e.span, ty);
        self.check_literal_range(&kind, ty, e.span);
        mir::Expr {
            id: self.ids.fresh(),
            kind,
            ty,
            span: e.span,
        }
    }

    /// The ground backstop of the checker's pointee check.
    fn check_ptr_pointee(&mut self, op: &str, ty: Ty<'tcx>, span: Option<Span>) {
        if let Some(reason) = crate::semi::ty_eval::ptr_pointee_rejection(ty) {
            self.error(
                span,
                format!(
                    "`core::ptr::{op}` cannot access the type of this instantiation ({reason})"
                ),
            );
        }
    }

    /// The `bigint` intrinsics take a `Nat` or an `Int`, and
    /// `trunci_overflow` truncates to a fixed-width integer. The checker
    /// enforces this where it sees the types; generic callers reach here.
    fn check_bigint_intrinsic(
        &mut self,
        func: crate::intrinsic::BigIntFn,
        args: &[Expr<'tcx>],
        result_ty: Ty<'tcx>,
        subst: &Subst<'tcx>,
        span: Option<Span>,
    ) {
        let name = func.as_str();
        let integer = args.first().map(|a| self.ground.ty(a.ty, subst));
        if func.takes_integer() && !integer.is_some_and(|ty| ty.bigint().is_some()) {
            self.error(
                span,
                format!("`core::intrinsic::bigint::{name}` takes a `Nat` or an `Int`"),
            );
        }
        if func == crate::intrinsic::BigIntFn::TrunciOverflow
            && !matches!(result_ty.kind(), TyKind::Tuple([fixed, _]) if matches!(fixed.kind(), TyKind::Int(_)))
        {
            self.error(
                span,
                format!("`core::intrinsic::bigint::{name}` truncates to a fixed-width integer"),
            );
        }
    }

    /// A numeric literal is arbitrary-precision until here; now that its type
    /// is ground, reject values the type cannot hold. Integers must be in
    /// range; a float that would round to infinity is an error (there is no
    /// literal syntax for `inf`, so it can only be a mistake). Checked on the
    /// *lowered* kind so folded negations (`-128 : i8`) see the signed value.
    fn check_literal_range(
        &mut self,
        kind: &mir::ExprKind<'tcx>,
        ty: Ty<'tcx>,
        span: Option<Span>,
    ) {
        match *kind {
            mir::ExprKind::ConstInt(n) => match *ty.kind() {
                TyKind::Int(int_ty) if !literal::int_fits(n, int_ty) => {
                    self.error(
                        span,
                        format!(
                            "integer literal `{n}` is out of range for `{}`",
                            int_ty_name(int_ty)
                        ),
                    );
                }
                _ if *n < 0 && matches!(ty.bigint(), Some((BigIntTy::Nat, _))) => {
                    self.error(
                        span,
                        format!("integer literal `{n}` is out of range for `Nat`"),
                    );
                }
                _ => {}
            },
            mir::ExprKind::ConstFloat(f) => {
                if let TyKind::Fp(fp) = *ty.kind()
                    && let Some((exp_bits, mant_bits)) = literal::ieee_params(fp)
                    && f.to_ieee_bits(exp_bits, mant_bits).is_err()
                {
                    self.error(
                        span,
                        format!(
                            "float literal `{f}` is out of range for `{}` (it would round to infinity)",
                            fp_ty_name(fp)
                        ),
                    );
                }
            }
            _ => {}
        }
    }

    fn lower_kind(
        &mut self,
        kind: &ExprKind<'tcx>,
        subst: &Subst<'tcx>,
        span: Option<Span>,
        result_ty: Ty<'tcx>,
    ) -> mir::ExprKind<'tcx> {
        use mir::ExprKind as M;
        match kind {
            ExprKind::GlobalStr(s) => M::GlobalStr(*s),
            ExprKind::ConstSeq(elems) => M::ConstSeq(elems),
            ExprKind::TraitCall {
                trait_def,
                method,
                ty_args,
                args,
            } => {
                let ty_args = self.ground_args(ty_args, subst);
                match self.resolve_trait_call(*trait_def, *method, ty_args, span) {
                    Some(TraitCallTarget::Call {
                        target,
                        ty_args: callee_args,
                        regional,
                    }) => {
                        if !self.check_kernel_call(target, result_ty, span) {
                            return M::Poison;
                        }
                        self.enqueue(target, callee_args, false, span);
                        let callee = self.symbol_of(target, callee_args);
                        M::Call {
                            callee,
                            args: self.lower_slice(args, subst),
                            regional,
                        }
                    }
                    Some(TraitCallTarget::Intrinsic(op)) => {
                        if self.inside_kernel {
                            self.error(span, "host trait operations are not allowed in a kernel");
                            return M::Poison;
                        }
                        let lowered = self.lower_slice(args, subst);
                        if let [l, r] = lowered {
                            M::Cmp(l, op, r)
                        } else {
                            self.error(
                                span,
                                "an operator-trait method takes exactly a receiver and one operand",
                            );
                            M::Poison
                        }
                    }
                    Some(TraitCallTarget::Operator(method)) => {
                        if self.inside_kernel {
                            self.error(span, "host trait operations are not allowed in a kernel");
                            return M::Poison;
                        }
                        use crate::semi::lang::OperatorMethod;
                        let operands = self.lower_slice(args, subst);
                        let operation = match (method, method.arith()) {
                            (_, Some(arith)) => operands
                                .try_into()
                                .ok()
                                .map(|operands| Operation::Arith(arith, operands)),
                            (OperatorMethod::Neg, None) => {
                                operands.try_into().ok().map(Operation::Negate)
                            }
                            (_, None) => operands.try_into().ok().map(Operation::Not),
                        };
                        let Some(operation) = operation else {
                            self.error(
                                span,
                                "wrong number of operands to an operator-trait method",
                            );
                            return M::Poison;
                        };
                        operation.node(result_ty)
                    }
                    Some(TraitCallTarget::ThreeWay) => {
                        if self.inside_kernel {
                            self.error(span, "host trait operations are not allowed in a kernel");
                            return M::Poison;
                        }
                        match self.three_way_call(ty_args[0], *trait_def, *method, span) {
                            Some(callee) => M::Call {
                                callee,
                                args: self.lower_slice(args, subst),
                                regional: false,
                            },
                            None => M::Poison,
                        }
                    }
                    // The failure is already reported; poison keeps the
                    // instance lowering so one bad call yields one report.
                    None => M::Poison,
                }
            }
            ExprKind::TraitConst {
                trait_def,
                name,
                ty_args,
            } => {
                let self_ty = self.ground.ty(ty_args[0], subst);
                // The value lowers as the expression denoting it: a literal,
                // a `ConstSeq`, or a record constructor call. HIR expression
                // ids only key facts recorded during elaboration, so the
                // constructor's field expressions are numbered locally.
                match self.resolve_trait_const(*trait_def, *name, self_ty, span) {
                    Some(value) => {
                        let mut next = 0;
                        let kind = crate::semi::const_eval::const_value_kind(
                            self.tcx,
                            self.record_defs,
                            &value,
                            span,
                            &mut || {
                                next += 1;
                                hir::ExprId(next)
                            },
                        );
                        self.lower_kind(&kind, subst, span, result_ty)
                    }
                    None => M::Poison,
                }
            }
            ExprKind::ConstChar(c) => M::ConstChar(*c),
            ExprKind::ConstInt(n) => M::ConstInt(n),
            ExprKind::ConstFloat(f) => M::ConstFloat(f),
            ExprKind::ConstBool(b) => M::ConstBool(*b),
            ExprKind::Var(v) => M::Var(*v),
            ExprKind::Poison => M::Poison,
            // Negation of a literal folds into the constant, so `-128 : i8`
            // (and `-9223372036854775808 : i64`) is a single in-range value
            // by the time the range check above sees it. The exception is
            // `-0.0`: an exact decimal has no negative zero (IEEE signed zero
            // is a binary-format artifact), so it stays a runtime negation —
            // folding it would turn `-0.0` into `+0.0` and flip, e.g., the
            // sign of `1.0 / -0.0`.
            ExprKind::Negate(e) => match &e.kind {
                ExprKind::ConstInt(n) => M::ConstInt(self.tcx.alloc(-(*n).clone())),
                ExprKind::ConstFloat(f) if *f.mantissa() != 0 => {
                    M::ConstFloat(self.tcx.alloc(f.neg()))
                }
                _ => {
                    let operand = self.tcx.alloc([self.lower_expr(e, subst)]);
                    Operation::Negate(operand).node(result_ty)
                }
            },
            ExprKind::Not(e) => {
                let operand = self.tcx.alloc([self.lower_expr(e, subst)]);
                Operation::Not(operand).node(result_ty)
            }
            ExprKind::Arith(l, op, r) => {
                let operands = [self.lower_expr(l, subst), self.lower_expr(r, subst)];
                Operation::Arith(*op, self.tcx.alloc(operands)).node(result_ty)
            }
            ExprKind::Cmp(l, op, r) => {
                // Only scalars lower intrinsically. A non-scalar can reach
                // this expression when an operand's type was solved *after*
                // the operator committed to the scalar path (a late-solved
                // hole).
                let ty = self.ground.ty(l.ty, subst);
                // `str` and the built-in integers compare intrinsically too:
                // codegen lowers their comparisons through dedicated ops.
                if !ty.is_scalar() && !matches!(ty.kind(), TyKind::Str) && ty.bigint().is_none() {
                    let shown = match ty.kind() {
                        TyKind::Record { def, .. } => self.defs.path(*def).display(self.resolver),
                        _ => format!("{ty:?}"),
                    };
                    self.error(
                        l.span,
                        format!(
                            "cannot compare `{shown}` intrinsically: the operand's \
                             type was inferred after the operator chose the scalar \
                             path; annotate the operand so the comparison dispatches \
                             through the comparison traits"
                        ),
                    );
                }
                M::Cmp(self.lower_ref(l, subst), *op, self.lower_ref(r, subst))
            }
            ExprKind::TypeOffset(t) => {
                let t = self.ground.ty(*t, subst);
                self.note_records(t);
                self.check_ptr_pointee("type_offset", t, span);
                M::TypeOffset(t)
            }
            ExprKind::Cast(e, t) => {
                let t = self.ground.ty(*t, subst);
                self.note_records(t);
                let from = self.ground.ty(e.ty, subst);
                // The checker rejects these casts when it sees both types; a
                // generic cast reaches here once its instance is known.
                if let Some(reason) = bigint_cast_rejection(from, t) {
                    let name = |ty: Ty<'_>| match ty.bigint() {
                        Some((int, false)) => int.name().to_owned(),
                        Some((int, true)) => format!("Arc<{}>", int.name()),
                        None => scalar_ty_name(ty),
                    };
                    self.error(
                        span,
                        format!("cannot cast `{}` to `{}`: {reason}", name(from), name(t)),
                    );
                }
                M::Cast(self.lower_ref(e, subst), t)
            }
            ExprKind::If(c, t, f) => M::If(
                self.lower_ref(c, subst),
                self.lower_ref(t, subst),
                self.lower_ref(f, subst),
            ),
            ExprKind::RegionRun(e) => M::RegionRun(self.lower_ref(e, subst)),
            ExprKind::Proj(e, idx) => {
                let read = MemberRead::new(idx, &[], false);
                self.check_arc_members_read(e.ty, &[read], subst, e.span);
                let base = self.lower_ref(e, subst);
                M::Proj(base, self.tcx.alloc_slice(idx))
            }
            ExprKind::Assign(d, i, s) => {
                M::Assign(self.lower_ref(d, subst), *i, self.lower_ref(s, subst))
            }
            ExprKind::Let {
                var, name, value, ..
            } => M::Let {
                var: *var,
                name: *name,
                value: self.lower_ref(value, subst),
            },
            ExprKind::Seq(es) => M::Seq(self.lower_slice(es, subst)),
            ExprKind::Tuple(es) => M::Tuple(self.lower_slice(es, subst)),
            ExprKind::While {
                state,
                initial,
                condition,
                body,
            } => M::While {
                state: *state,
                initial: self.lower_ref(initial, subst),
                condition: self.lower_ref(condition, subst),
                body: self.lower_ref(body, subst),
            },
            ExprKind::Launch {
                target,
                ty_args,
                args,
            } => {
                let ty_args = self.ground_args(ty_args, subst);
                self.enqueue(*target, ty_args, false, span);
                let callee = self.symbol_of(*target, ty_args);
                M::Launch {
                    callee,
                    args: self.lower_slice(args, subst),
                }
            }
            ExprKind::FuncCall {
                target,
                ty_args,
                args,
                regional,
            } => {
                if !self.check_kernel_call(*target, result_ty, span) {
                    return M::Poison;
                }
                let ty_args = self.ground_args(ty_args, subst);
                // `Arc`-colored integers at a lifted method's call select its
                // atomic instance: a method called on an `Arc<Nat>`/`Arc<Int>`
                // receiver, or any such call inside a lifted body.
                let atomic = self.lifted.contains(*target)
                    && (result_ty.mentions_bigint(true)
                        || args
                            .iter()
                            .any(|a| self.ground.ty(a.ty, subst).mentions_bigint(true)));
                self.enqueue(*target, ty_args, atomic, span);
                let callee = self.instance_symbol(Instance {
                    def: *target,
                    ty_args,
                    atomic,
                });
                M::Call {
                    callee,
                    args: self.lower_slice(args, subst),
                    regional: *regional,
                }
            }
            ExprKind::Intrinsic { op, args } => {
                if let crate::intrinsic::IntrinsicOp::Object { func } = *op {
                    let ty = self.ground.ty(args[0].ty, subst);
                    if let Some(reason) = crate::semi::ty_eval::object_operand_rejection(
                        |def| self.record_defs.get(&def).map(|r| r.default_cap),
                        ty,
                        func,
                    ) {
                        self.error(span, format!("`core::object::{}` can only be applied to an RC-managed object; rejected in this instantiation: {reason}", func.as_str()));
                    }
                }
                if let crate::intrinsic::IntrinsicOp::BigInt { func } = *op {
                    self.check_bigint_intrinsic(func, args, result_ty, subst, span);
                }
                if let crate::intrinsic::IntrinsicOp::Ptr { func, .. } = *op {
                    let accessed = match func {
                        crate::intrinsic::PtrFn::Load => Some(result_ty),
                        crate::intrinsic::PtrFn::Store => Some(self.ground.ty(args[1].ty, subst)),
                        _ => None,
                    };
                    if let Some(ty) = accessed {
                        self.check_ptr_pointee(func.as_str(), ty, span);
                    }
                }
                M::Intrinsic {
                    op: *op,
                    args: self.lower_slice(args, subst),
                }
            }
            ExprKind::CompoundCall {
                target,
                ty_args,
                args,
            } => {
                let ty_args = self.ground_args(ty_args, subst);
                let record = self.record_symbol(*target, ty_args);
                M::Ctor {
                    record,
                    args: self.lower_slice(args, subst),
                }
            }
            ExprKind::VariantCall {
                target,
                ty_args,
                variant,
                args,
            } => {
                let ty_args = self.ground_args(ty_args, subst);
                let record = self.record_symbol(*target, ty_args);
                M::Variant {
                    record,
                    variant: *variant,
                    args: self.lower_slice(args, subst),
                }
            }
            ExprKind::NullableCall(opt) => {
                M::NullableCall(opt.as_ref().map(|e| self.lower_ref(e, subst)))
            }
            ExprKind::ClosureCall { target, args } => M::ClosureCall {
                target: self.lower_ref(target, subst),
                args: self.lower_slice(args, subst),
            },
            ExprKind::Closure(c) => {
                let closure = self.lower_closure(c, subst);
                if result_ty.closure().is_some_and(|(.., atomic)| atomic) {
                    self.check_arc_closure_captures(closure.captures, span);
                }
                M::Closure(closure)
            }
            ExprKind::Async(c) => {
                if !self.inside_kernel {
                    self.error(
                        span,
                        "async blocks are only allowed inside a #[kernel] function",
                    );
                }
                let captures = self.lower_var_tys(&c.captures, subst);
                let body = self.lower_ref(&c.body, subst);
                if let Err(reason) = crate::async_check::mir(captures, body, result_ty) {
                    self.error(span, reason);
                }
                M::Async(mir::ClosureExpr {
                    captures,
                    params: &[],
                    body,
                })
            }
            ExprKind::ArrayOp { op, args } => {
                // The ground half of the array element checks: semi lets a
                // generic element through, so an instantiation is the first
                // point where `[T; n]` can ground to an inadmissible element
                // — or where `tabulate`/`fold` (whose raw views carry no
                // per-element ownership hooks) can meet an rc element.
                use crate::intrinsic::ArrayFn;
                use crate::semi::ty::TyKind;
                use crate::semi::ty_eval::{array_element_rejection, is_plain_scalar_or_deferred};
                let arg0 = args.first().map(|a| self.ground.ty(a.ty, subst));
                // The constructors' payload operand is the *last* argument
                // (dynamic extents, if any, lead).
                let last = args.last().map(|a| self.ground.ty(a.ty, subst));
                let elem = match op {
                    // `splat`'s payload argument *is* an element value.
                    ArrayFn::Splat => last,
                    // `tabulate`'s kernel returns the element.
                    ArrayFn::Tabulate => last.and_then(|t| match t.kind() {
                        TyKind::Closure { ret, .. } => Some(*ret),
                        _ => None,
                    }),
                    // Everything else operates on an array base.
                    _ => arg0.and_then(|t| t.array().map(|(elem, ..)| elem)),
                };
                // Type-level `array_element_rejection` is enforced by
                // `check_arc_inners` for every grounded `TyKind::Array`.
                // Enforce the stricter scalar-only rule for `tabulate` and
                // `fold` when the element type itself is valid.
                if let Some(elem) = elem
                    && matches!(op, ArrayFn::Tabulate | ArrayFn::Fold)
                    && array_element_rejection(
                        |def| self.record_defs.get(&def).map(|r| r.default_cap),
                        elem,
                    )
                    .is_none()
                    && !is_plain_scalar_or_deferred(elem)
                {
                    self.error(
                        span,
                        format!("`{}` does not support rc element types yet", op.as_str()),
                    );
                }
                M::ArrayOp {
                    op: *op,
                    args: self.lower_slice(args, subst),
                }
            }
            // Recheck tensor shape and element constraints after generic
            // substitution, before any backend operation is constructed.
            ExprKind::TensorOp { op, args } => {
                if op.is_kernel() && !self.inside_kernel {
                    self.error(
                        span,
                        "this tensor intrinsic is only allowed inside a #[kernel] function",
                    );
                }
                let args = self.lower_slice(args, subst);
                if let Err(reason) = crate::async_check::mir_tensor_op(*op, result_ty, args) {
                    self.error(span, reason);
                }
                M::TensorOp { op: *op, args }
            }
            ExprKind::Match(scrut, tree) => {
                let scrut_ty = self.ground.ty(scrut.ty, subst);
                if self.inside_kernel && !matches!(scrut_ty.kind(), TyKind::Int(_)) {
                    self.error(scrut.span, "kernel match scrutinee must be an integer");
                    return M::Poison;
                }
                self.check_match_keys(tree, scrut_ty, &mut Vec::new(), scrut.span);
                let mut reads = Vec::new();
                tree_reads(tree, &mut Vec::new(), &mut reads);
                self.check_arc_members_read(scrut.ty, &reads, subst, scrut.span);
                M::Match(self.lower_ref(scrut, subst), self.lower_tree(tree, subst))
            }
        }
    }

    /// Resolve a decision-tree occurrence after specialization. Variant arms
    /// refine each payload child; Nullable::NonNull refines the same occurrence
    /// to its inner type. Longest-prefix lookup preserves outer refinements
    /// while a deeper constructor is inspected, and the newest exact refinement
    /// wins for nested nullable/enum combinations.
    fn match_occurrence_type(
        &self,
        root: Ty<'tcx>,
        path: &[u32],
        refinements: &[(Vec<u32>, Ty<'tcx>)],
    ) -> Option<Ty<'tcx>> {
        let refined = refinements
            .iter()
            .enumerate()
            .filter(|(_, (prefix, _))| path.starts_with(prefix))
            .max_by_key(|(order, (prefix, _))| (prefix.len(), *order));
        let (mut ty, suffix) = match refined {
            Some((_, (prefix, ty))) => (*ty, &path[prefix.len()..]),
            None => (root, path),
        };
        for index in suffix {
            while let TyKind::Arc(inner) = *ty.kind() {
                ty = inner;
            }
            ty = match *ty.kind() {
                TyKind::Tuple(fields) => *fields.get(*index as usize)?,
                TyKind::Record { def, args, .. } => {
                    let record = self.record_defs.get(&def)?;
                    let field = match record.fields.as_ref()? {
                        RecordFields::Named(fields) => fields.get(*index as usize)?.1,
                        RecordFields::Unnamed(fields) => fields.get(*index as usize)?.0,
                        // Enum payload positions require a preceding variant
                        // refinement; they are not fields of the whole enum.
                        RecordFields::Variants(_) | RecordFields::Unit | RecordFields::Opaque => {
                            return None;
                        }
                    };
                    let subst: Subst<'tcx> = record
                        .ty_params
                        .iter()
                        .map(|(_, generic)| *generic)
                        .zip(args.iter().copied())
                        .collect();
                    self.ground.ty(field, &subst)
                }
                _ => return None,
            };
        }
        while let TyKind::Arc(inner) = *ty.kind() {
            ty = inner;
        }
        Some(ty)
    }

    /// The `core` enum declaring the constructors of a built-in integer.
    fn bigint_def(&self, ty: BigIntTy) -> Option<DefId> {
        use crate::semi::lang::LangItem;
        let item = match ty {
            BigIntTy::Nat => LangItem::Nat,
            BigIntTy::Int => LangItem::Int,
        };
        self.lang
            .iter()
            .find_map(|(&def, &found)| (found == item).then_some(def))
    }

    /// Check all integer keys against the ground type at their occurrence,
    /// including host matches and keys nested inside products/constructors.
    /// This prevents an impossible negative unsigned pattern from becoming a
    /// valid two's-complement switch key in the backend.
    fn check_match_keys(
        &mut self,
        tree: &DecisionTree<'tcx>,
        root: Ty<'tcx>,
        refinements: &mut Vec<(Vec<u32>, Ty<'tcx>)>,
        span: Option<Span>,
    ) {
        match tree {
            DecisionTree::Guard {
                success, failure, ..
            } => {
                self.check_match_keys(success, root, refinements, span);
                self.check_match_keys(failure, root, refinements, span);
            }
            DecisionTree::Switch { scrutinee, cases } => {
                let Some(ty) = self.match_occurrence_type(root, &scrutinee.0, refinements) else {
                    self.error(span, "invalid pattern decision-tree projection");
                    return;
                };
                match cases {
                    SwitchCases::Int {
                        cases,
                        ranges,
                        default,
                    } => {
                        for (_, branch) in ranges {
                            self.check_match_keys(branch, root, refinements, span);
                        }
                        let fits = |key: &literal::Integer| match *ty.kind() {
                            TyKind::Int(int_ty) => Some(literal::int_fits(key, int_ty)),
                            TyKind::BigInt(BigIntTy::Nat) => Some(*key >= 0),
                            TyKind::BigInt(BigIntTy::Int) => Some(true),
                            _ => None,
                        };
                        for (key, branch) in cases {
                            let Some(fits) = fits(key) else {
                                self.error(span, "integer pattern requires an integer scrutinee");
                                return;
                            };
                            if !fits {
                                self.error(span, format!(
                                    "integer pattern `{key}` is out of range for match scrutinee"
                                ));
                            }
                            self.check_match_keys(branch, root, refinements, span);
                        }
                        self.check_match_keys(default, root, refinements, span);
                    }
                    SwitchCases::Ctor(arms) => {
                        let (def, args) = match *ty.kind() {
                            TyKind::Record { def, args, .. } => (def, args),
                            TyKind::BigInt(b) => match self.bigint_def(b) {
                                Some(def) => (def, &[][..]),
                                None => {
                                    self.error(span, "unknown enum in pattern decision tree");
                                    return;
                                }
                            },
                            _ => {
                                self.error(span, "variant pattern requires an enum scrutinee");
                                return;
                            }
                        };
                        let Some(record) = self.record_defs.get(&def) else {
                            self.error(span, "unknown enum in pattern decision tree");
                            return;
                        };
                        let Some(RecordFields::Variants(variants)) = &record.fields else {
                            self.error(span, "variant pattern requires an enum scrutinee");
                            return;
                        };
                        if arms.len() != variants.len() {
                            self.error(
                                span,
                                "pattern decision tree has the wrong number of enum branches",
                            );
                            return;
                        }
                        let subst: Subst<'tcx> = record
                            .ty_params
                            .iter()
                            .map(|(_, generic)| *generic)
                            .zip(args.iter().copied())
                            .collect();
                        let payloads: Vec<Vec<_>> = variants
                            .iter()
                            .map(|variant| {
                                variant
                                    .fields
                                    .iter()
                                    .map(|field| self.ground.ty(*field, &subst))
                                    .collect()
                            })
                            .collect();
                        for (branch, fields) in arms.iter().zip(payloads) {
                            let mark = refinements.len();
                            for (index, ty) in fields.into_iter().enumerate() {
                                let mut path = scrutinee.0.clone();
                                path.push(index as u32);
                                refinements.push((path, ty));
                            }
                            self.check_match_keys(branch, root, refinements, span);
                            refinements.truncate(mark);
                        }
                    }
                    SwitchCases::Nullable { non_null, null } => {
                        let TyKind::Nullable(inner) = *ty.kind() else {
                            self.error(span, "nullable pattern requires a nullable scrutinee");
                            return;
                        };
                        let mark = refinements.len();
                        refinements.push((scrutinee.0.clone(), inner));
                        self.check_match_keys(non_null, root, refinements, span);
                        refinements.truncate(mark);
                        self.check_match_keys(null, root, refinements, span);
                    }
                    SwitchCases::Bool { if_true, if_false } => {
                        self.check_match_keys(if_true, root, refinements, span);
                        self.check_match_keys(if_false, root, refinements, span);
                    }
                    SwitchCases::Char { cases, default } => {
                        for (_, branch) in cases {
                            self.check_match_keys(branch, root, refinements, span);
                        }
                        self.check_match_keys(default, root, refinements, span);
                    }
                    SwitchCases::String { cases, default } => {
                        for (_, branch) in cases {
                            self.check_match_keys(branch, root, refinements, span);
                        }
                        self.check_match_keys(default, root, refinements, span);
                    }
                }
            }
            DecisionTree::Leaf { .. } | DecisionTree::Uncovered | DecisionTree::Unreachable => {}
        }
    }

    fn reject_kernel_escape(&mut self, ty: Ty<'tcx>, span: Option<Span>, position: &str) {
        if crate::semi::ctxt::contains_kernel_value(ty) {
            self.error(
                span,
                format!("this instantiation puts a scope-confined kernel value in {position}"),
            );
        }
    }

    fn lower_closure(
        &mut self,
        c: &hir::ClosureExpr<'tcx>,
        subst: &Subst<'tcx>,
    ) -> mir::ClosureExpr<'tcx> {
        // Flex-escape rules (a flex value may not be captured/returned) are a
        // *flexivity* concern and are enforced at the Semi stage on concrete
        // records; monomorphization only verifies the regional requirement at the
        // call boundary (see the worklist loop).
        let captures = self.lower_var_tys(&c.captures, subst);
        let params = self.lower_var_tys(&c.params, subst);
        let body = self.lower_ref(&c.body, subst);
        for &(_, ty) in captures {
            self.reject_kernel_escape(ty, c.body.span, "a closure capture");
        }
        for &(_, ty) in params {
            self.reject_kernel_escape(ty, c.body.span, "a closure parameter");
        }
        self.reject_kernel_escape(body.ty, c.body.span, "a closure result");
        mir::ClosureExpr {
            captures,
            params,
            body,
        }
    }

    /// The ground half of the creation-site check of an `Arc` closure: the
    /// elaborator defers a capture type that a generic blocks
    /// (*agentic-note*: design-thread-safety-s3-2).
    fn check_arc_closure_captures(
        &mut self,
        captures: &[(hir::VarId, Ty<'tcx>)],
        span: Option<Span>,
    ) {
        for &(_, ty) in captures {
            let env = self.sync_env(None);
            let SyncVerdict::NotSync(witness) = crate::semi::traits::sync::sync_verdict(&env, ty)
            else {
                continue;
            };
            self.error(
                span,
                format!(
                    "this instantiation grounds an `Arc` closure whose capture is not \
                     `Sync`: {}",
                    witness.describe()
                ),
            );
        }
    }

    /// Ground a `(var, type)` list (closure captures/params) into an arena slice.
    fn lower_var_tys(
        &mut self,
        vars: &[(hir::VarId, Ty<'tcx>)],
        subst: &Subst<'tcx>,
    ) -> &'tcx [(hir::VarId, Ty<'tcx>)] {
        let grounded: Vec<(hir::VarId, Ty<'tcx>)> = vars
            .iter()
            .map(|(v, t)| {
                let t = self.ground.ty(*t, subst);
                self.note_records(t);
                (*v, t)
            })
            .collect();
        self.tcx.alloc_slice(&grounded)
    }

    /// Lower a decision tree and arena-allocate it.
    fn lower_tree_ref(
        &mut self,
        tree: &DecisionTree<'tcx>,
        subst: &Subst<'tcx>,
    ) -> &'tcx mir::DecisionTree<'tcx> {
        let lowered = self.lower_tree(tree, subst);
        self.tcx.alloc(lowered)
    }

    /// Copy pattern bindings into the arena (each scrutinee path is its own slice).
    fn lower_bindings(
        &self,
        bindings: &[(hir::VarId, hir::PatVarRef)],
    ) -> &'tcx [mir::Binding<'tcx>] {
        let copied: Vec<mir::Binding<'tcx>> = bindings
            .iter()
            .map(|(var, path)| (*var, self.tcx.alloc_slice(&path.0)))
            .collect();
        self.tcx.alloc_slice(&copied)
    }

    fn lower_tree(
        &mut self,
        tree: &DecisionTree<'tcx>,
        subst: &Subst<'tcx>,
    ) -> mir::DecisionTree<'tcx> {
        use mir::DecisionTree as M;
        match tree {
            DecisionTree::Uncovered => M::Uncovered,
            DecisionTree::Unreachable => M::Unreachable,
            DecisionTree::Leaf { body, bindings } => M::Leaf {
                body: self.lower_ref(body, subst),
                bindings: self.lower_bindings(bindings),
            },
            DecisionTree::Guard {
                bindings,
                guard,
                success,
                failure,
            } => {
                let bindings = self.lower_bindings(bindings);
                M::Guard {
                    bindings,
                    guard: self.lower_ref(guard, subst),
                    success: self.lower_tree_ref(success, subst),
                    failure: self.lower_tree_ref(failure, subst),
                }
            }
            DecisionTree::Switch { scrutinee, cases } => {
                let scrutinee = self.tcx.alloc_slice(&scrutinee.0);
                M::Switch {
                    scrutinee,
                    cases: self.lower_cases(cases, subst),
                }
            }
        }
    }

    /// Lower a list of `(key, sub-tree)` arms into an arena slice.
    fn lower_keyed<K: Copy>(
        &mut self,
        arms: &[(K, DecisionTree<'tcx>)],
        subst: &Subst<'tcx>,
    ) -> &'tcx [(K, mir::DecisionTree<'tcx>)] {
        let lowered: Vec<(K, mir::DecisionTree<'tcx>)> = arms
            .iter()
            .map(|(k, t)| (*k, self.lower_tree(t, subst)))
            .collect();
        self.tcx.alloc_slice(&lowered)
    }

    fn lower_cases(
        &mut self,
        cases: &SwitchCases<'tcx>,
        subst: &Subst<'tcx>,
    ) -> mir::SwitchCases<'tcx> {
        use mir::SwitchCases as M;
        match cases {
            SwitchCases::Int {
                cases,
                ranges,
                default,
            } => M::Int {
                cases: self.lower_keyed(cases, subst),
                ranges: {
                    let lowered: Vec<_> = ranges
                        .iter()
                        .map(|(r, t)| (*r, self.lower_tree(t, subst)))
                        .collect();
                    self.tcx.alloc_slice(&lowered)
                },
                default: self.lower_tree_ref(default, subst),
            },
            SwitchCases::Bool { if_true, if_false } => M::Bool {
                if_true: self.lower_tree_ref(if_true, subst),
                if_false: self.lower_tree_ref(if_false, subst),
            },
            SwitchCases::Char { cases, default } => {
                let lowered = self.lower_keyed(cases, subst);
                M::Char {
                    cases: self.tcx.alloc_slice(lowered),
                    default: self.lower_tree_ref(default, subst),
                }
            }
            SwitchCases::Ctor(arms) => {
                let lowered: Vec<mir::DecisionTree<'tcx>> =
                    arms.iter().map(|t| self.lower_tree(t, subst)).collect();
                M::Ctor(self.tcx.alloc_slice(&lowered))
            }
            SwitchCases::String { cases, default } => M::String {
                cases: self.lower_keyed(cases, subst),
                default: self.lower_tree_ref(default, subst),
            },
            SwitchCases::Nullable { non_null, null } => M::Nullable {
                non_null: self.lower_tree_ref(non_null, subst),
                null: self.lower_tree_ref(null, subst),
            },
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::semi::elaborate;
    use crate::semi::hir::InlineMode;
    use crate::{surface, with_tcx};

    /// Elaborate `source`, monomorphize it (asserting no diagnostics), and hand
    /// the program to `f`.
    fn with_full<R>(source: &str, f: impl FnOnce(&mir::Program<'_>) -> R) -> R {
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
            let (full, reports) = monomorphize(&elab.mono_input());
            assert!(
                reports.is_empty(),
                "unexpected mono diagnostics: {reports:#?}"
            );
            f(&full)
        })
    }

    #[test]
    fn kernel_integer_patterns_check_the_specialized_range() {
        for source in [
            "#[kernel] pub fn bad(key: u8) -> i32 { match key { -1 => 1, _ => 0 } }",
            "#[kernel] pub fn bad(key: i8) -> i32 { match key { 128 => 1, _ => 0 } }",
            "#[kernel] fn choose<T: Integral>(key: T) -> i32 { match key { -1 => 1, _ => 0 } } #[kernel] pub fn bad(key: u64) -> i32 { choose(key) }",
        ] {
            let reports = mono_reports(source);
            assert!(
                reports
                    .iter()
                    .any(|m| m.contains("integer pattern") && m.contains("out of range")),
                "{reports:?}"
            );
        }
        assert!(mono_reports("#[kernel] pub fn good(key: i8) -> i32 { match key { -128 => 1, 127 => 2, _ => 0 } }").is_empty());
    }

    #[test]
    fn integer_patterns_reject_invalid_ground_ranges_in_nested_host_matches() {
        for source in [
            "pub fn bad(x: u64) -> i32 { match x { -1 => 1, _ => 0 } }",
            "pub fn bad(x: i8) -> i32 { match x { -129 => 1, _ => 0 } }",
            "pub fn bad(x: (bool, (u8,))) -> i32 { match x { (true, (-1,)) => 1, _ => 0 } }",
            "fn pick<T: Integral>(x: (T,)) -> i32 { match x { (-1,) => 1, _ => 0 } } pub fn bad(x: (u64,)) -> i32 { pick(x) }",
            "pub enum E<T> { Empty, Value((T,)) } pub fn bad(x: E<u8>) -> i32 { match x { E::Value((-1,)) => 1, _ => 0 } }",
            "pub enum E<T> { Empty, Value(T) } fn pick<T: Integral>(x: E<T>) -> i32 { match x { E::Value(128) => 1, _ => 0 } } pub fn bad(x: E<i8>) -> i32 { pick(x) }",
            "pub enum E<T> { Value(T) } pub fn bad(x: Nullable<E<u8>>) -> i32 { match x { Nullable::NonNull(E::Value(-1)) => 1, _ => 0 } }",
            "pub enum E<T> { Value(T) } fn pick<T: Integral>(x: Nullable<E<T>>) -> i32 { match x { Nullable::NonNull(E::Value(-1)) => 1, _ => 0 } } pub fn bad(x: Nullable<E<u64>>) -> i32 { pick(x) }",
            "pub enum E<T> { Value(T) } pub fn bad(x: Arc<E<u8>>) -> i32 { match x { E::Value(-1) => 1, _ => 0 } }",
            "pub struct Wrapper<T> { value: (T,) } fn pick<T: Integral>(x: Wrapper<T>) -> i32 { match x.value { (-1,) => 1, _ => 0 } } pub fn bad(x: Wrapper<u8>) -> i32 { pick(x) }",
            "pub enum E { Signed(i8), Unsigned(u8) } pub fn bad(x: E) -> i32 { match x { E::Signed(-128) => 1, E::Unsigned(-1) => 2, _ => 0 } }",
        ] {
            let reports = mono_reports(source);
            assert!(
                reports
                    .iter()
                    .any(|message| message.contains("integer pattern")
                        && message.contains("out of range")),
                "{source}: {reports:?}"
            );
        }
    }

    #[test]
    fn integer_patterns_preserve_valid_signed_minima_and_branch_refinements() {
        for source in [
            "pub fn good(x: i64) -> i32 { match x { -9223372036854775808 => 1, _ => 0 } }",
            "pub fn good(x: u64) -> i32 { match x { 18446744073709551615 => 1, _ => 0 } }",
            "fn pick<T: Integral>(x: (T,)) -> i32 { match x { (-128,) => 1, _ => 0 } } pub fn good(x: (i8,)) -> i32 { pick(x) }",
            "pub enum E { Signed(i8), Unsigned(u8) } pub fn good(x: E, flag: bool) -> i32 { match x { E::Signed(-128) if flag => 1, E::Signed(-128) => 2, E::Unsigned(255) => 3, _ => 0 } }",
            "pub enum E<T> { Empty, Value((T,)) } pub fn good(x: Nullable<E<i16>>) -> i32 { match x { Nullable::NonNull(E::Value((-32768,))) => 1, _ => 0 } }",
            "pub enum E<T> { Value(T) } pub fn good(x: Arc<E<i32>>) -> i32 { match x { E::Value(-2147483648) => 1, _ => 0 } }",
            "pub enum E<T> { Value(T) } pub fn good(x: Nullable<E<Nullable<E<i8>>>>) -> i32 { match x { Nullable::NonNull(E::Value(Nullable::NonNull(E::Value(-128)))) => 1, _ => 0 } }",
            "pub struct Wrapper<T> { value: (T,) } fn pick<T: Integral>(x: Wrapper<T>) -> i32 { match x.value { (-128,) => 1, _ => 0 } } pub fn good(x: Wrapper<i8>) -> i32 { pick(x) }",
        ] {
            let reports = mono_reports(source);
            assert!(reports.is_empty(), "{source}: {reports:?}");
        }
    }

    #[test]
    fn kernel_generic_match_checks_the_specialized_scrutinee() {
        let source = r#"
            #[kernel] fn choose<T>(x: T, value: i32) -> i32 { match x { _ => value } }
            #[kernel] pub fn bad(x: bool, value: i32) -> i32 { choose(x, value) }
        "#;
        assert!(
            mono_reports(source)
                .iter()
                .any(|m| m.contains("kernel match scrutinee must be an integer"))
        );
    }

    #[test]
    fn kernel_generic_integer_match_specializes_to_integer_cases() {
        let source = r#"
            #[kernel] fn choose<T: Integral>(x: T, a: T, b: T) -> T {
                match x { 0 => a, _ => b }
            }
            #[kernel] pub fn run(x: u64, a: u64, b: u64) -> u64 { choose(x, a, b) }
        "#;
        let text = mir_text(source);
        assert!(text.contains("switch"), "{text}");
        assert!(text.contains("u64"), "{text}");
    }

    fn symbols(full: &mir::Program<'_>) -> Vec<String> {
        full.functions
            .iter()
            .map(|f| full.symbol(f.symbol).to_string())
            .collect()
    }

    /// Elaborate (asserting success) and monomorphize, returning the mono
    /// diagnostics' messages.
    fn mono_reports(source: &str) -> Vec<String> {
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
            let (_, reports) = monomorphize(&elab.mono_input());
            reports.into_iter().map(|r| r.message).collect()
        })
    }

    /// A source-declared comparison tower (`#[lang]`, method-carrying —
    /// the same shape `core` ships), so operators on generics form
    /// `TraitCall`s and monomorphization exercises the method-less
    /// compiler-impl rewrites.
    const CMP_TOWER: &str = r#"
        #[lang("partial_eq")]
        pub trait PartialEq { fn eq(self: Self, other: Self) -> bool; }
        #[lang("eq")]
        pub trait Eq: PartialEq {}
        #[lang("partial_ord")]
        pub trait PartialOrd: PartialEq {
            fn lt(self: Self, other: Self) -> bool;
            fn le(self: Self, other: Self) -> bool;
            fn gt(self: Self, other: Self) -> bool;
            fn ge(self: Self, other: Self) -> bool;
        }
        #[lang("ordering")]
        pub enum [value] Ordering { Less, Equal, Greater }
        #[lang("ord")]
        pub trait Ord: Eq + PartialOrd { fn cmp(self: Self, other: Self) -> Ordering; }
    "#;

    /// Elaborate + monomorphize `source` (asserting both clean) and return
    /// the printed MIR program.
    fn mir_text(source: &str) -> String {
        use crate::full::mir::print::Printer as MirPrinter;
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
            let (full, reports) = monomorphize(&elab.mono_input());
            assert!(reports.is_empty(), "mono diagnostics: {reports:#?}");
            MirPrinter::new(&elab.defs, elab.resolver).program(&full)
        })
    }

    /// A shared record implementing the whole comparison tower — so what a
    /// texture renders is decided by the *bound* it is reached through, never
    /// by what the type happens to implement.
    const ORD_KEY: &str = r#"
        pub struct Key { value: i64 }
        impl PartialEq for Key {
            fn eq(self: Self, other: Self) -> bool { self.value == other.value }
        }
        impl Eq for Key {}
        impl PartialOrd for Key {
            fn lt(self: Self, other: Self) -> bool { self.value < other.value }
            fn le(self: Self, other: Self) -> bool { self.value <= other.value }
            fn gt(self: Self, other: Self) -> bool { self.value > other.value }
            fn ge(self: Self, other: Self) -> bool { self.value >= other.value }
        }
        impl Ord for Key {
            fn cmp(self: Self, other: Self) -> Ordering {
                if self.value < other.value { Ordering::Less } else {
                    if self.value == other.value { Ordering::Equal }
                    else { Ordering::Greater }
                }
            }
        }
    "#;

    /// A bounded container is not the only source of a comparison
    /// requirement: an `#[ffi(import)]` signature may bound its own generic,
    /// and its Rust body then compares the rendered values directly. The
    /// texture must carry that bridge — and exactly that one, even though
    /// `Key` implements the whole tower.
    #[test]
    fn foreign_textures_bind_only_their_own_release_glue() {
        let source = r#"
            #[ffi(rust = "::std::vec::Vec")] pub struct Bag<T>;
            pub struct First { n: i64 }
            pub struct Second { n: i64 }
            #[ffi(import)] pub fn own<T>(x: T) -> T [{ x }];
            pub fn first(x: Bag<First>) -> Bag<First> { own(x) }
            pub fn second(x: Bag<Second>) -> Bag<Second> { own(x) }
        "#;
        with_full(source, |full| {
            assert_eq!(full.ffi_rc_glue.len(), 2);
            let textures = full
                .ffi_imports
                .iter()
                .map(|t| (&t.texture, &t.release_bindings))
                .chain(
                    full.ffi_textures
                        .iter()
                        .map(|t| (&t.texture, &t.release_bindings)),
                );
            let mut count = 0;
            for (texture, bindings) in textures {
                assert_eq!(bindings.len(), 1, "{texture}");
                let release = bindings[0];
                assert!(full.ffi_rc_glue.iter().any(|glue| glue.release == release));
                assert!(
                    texture.contains(&format!("#[link_name = \"[:{}:]\"]", full.symbol(release)))
                );
                count += 1;
            }
            assert_eq!(count, 4);
        });
    }

    #[test]
    fn an_import_binder_bound_renders_its_own_bridge() {
        let source = format!(
            r#"{CMP_TOWER}{ORD_KEY}
            #[ffi(import)]
            pub fn same<T: PartialEq>(lhs: T, rhs: T) -> bool [{{ lhs == rhs }}];

            pub fn run(a: Key, b: Key) -> bool {{ same(a, b) }}"#
        );
        with_full(&source, |full| {
            let entries: Vec<_> = full
                .ffi_trait_glue
                .iter()
                .map(|glue| full.symbol(glue.entry))
                .collect();
            assert!(
                entries.iter().any(|entry| entry.ends_with("_ffi_eq")),
                "the binder's `PartialEq` bound defines no equality entry: {entries:?}"
            );
            assert_eq!(entries.len(), 1, "extra comparison entries: {entries:?}");

            let [texture] = full.ffi_imports.as_slice() else {
                panic!("expected exactly one import texture");
            };
            let texture = &texture.texture;
            assert!(
                texture.contains("impl ::reussir_rt::bridge::PartialEqBridge for"),
                "{texture}"
            );
            // Qualified: `EqBridge` is a suffix of `PartialEqBridge`, and
            // `OrdBridge` of `PartialOrdBridge`.
            for stronger in [
                "bridge::EqBridge for",
                "bridge::PartialOrdBridge for",
                "bridge::OrdBridge for",
            ] {
                assert!(
                    !texture.contains(stronger),
                    "the bound is `PartialEq`, yet the texture grants {stronger}:\n{texture}"
                );
            }
        });
    }

    /// **Resumability, PolyFFI edition**: bridge rendering reads the binder
    /// bounds a dump serializes, so a program resumed from its HIR must reach
    /// the same MIR — the same textures and the same comparison entries — as
    /// the one built from source. Losing the bound table does not degrade
    /// gracefully: it silently resumes a *different* program whose textures
    /// no longer compile.
    #[test]
    fn comparison_bridges_resume_from_parsed_hir() {
        use crate::full::mir::print::Printer as MirPrinter;
        use crate::semi::hir::build::parse_program;
        use crate::semi::hir::print::Printer as HirPrinter;

        // Both discovery routes at once: the container's declared `T: Ord`
        // and the import binder's own `T: PartialEq`.
        let source = format!(
            r#"{CMP_TOWER}{ORD_KEY}
            #[ffi(rust = "::std::collections::BTreeSet")]
            pub struct BTreeSet<T: Ord>;

            #[ffi(import)]
            pub fn insert<T: Ord>(set: BTreeSet<T>, value: T) -> BTreeSet<T> [{{
                set.insert(value)
            }}];

            #[ffi(import)]
            pub fn same<T: PartialEq>(lhs: T, rhs: T) -> bool [{{ lhs == rhs }}];

            pub fn run(set: BTreeSet<Key>, a: Key, b: Key) -> bool {{
                let grown = insert(set, a);
                same(a, b)
            }}"#
        );
        with_tcx(|tcx| {
            let interner = std::sync::Arc::new(reussir_syntax::new_threaded_interner());
            let parse = reussir_syntax::parse_with_interner(&source, interner.clone());
            assert!(parse.ok(), "{:#?}", parse.errors);
            let prog = surface::program(&parse.root);
            let elab = elaborate(tcx, &prog, &interner);
            assert!(!elab.has_errors(), "{:#?}", elab.reports);

            let (mir0, r0) = monomorphize(&elab.mono_input());
            assert!(r0.is_empty(), "{r0:#?}");
            let text0 = MirPrinter::new(&elab.defs, elab.resolver).program(&mir0);

            let strings = elab.strings.entries();
            let bounds = elab.bound_names();
            let lang = elab.lang.declared_by_def();
            let (traits, impls) =
                crate::semi::hir::trait_texts(&elab.traits, &elab.defs, elab.resolver);
            let hir_text = HirPrinter::new(&elab.defs, elab.resolver)
                .with_bounds(&bounds)
                .with_traits(&traits, &impls)
                .with_lang(&lang)
                .with_ffi_metadata(&elab.ffi_preludes, &elab.ffi_imports)
                .program(&elab.elaborated, &strings, &elab.records, &elab.trampolines);
            let mut parsed = parse_program(tcx, &hir_text).expect("re-parse HIR");
            let trait_db = parsed.rebuild_traits(tcx);
            let generic_env = parsed.rebuild_generic_env(&trait_db);
            let input = MonoInput {
                drop_order: parsed.drop_order,
                tcx,
                defs: &parsed.defs,
                resolver: &parsed.names,
                elaborated: &parsed.funcs,
                records: &parsed.records,
                trampolines: &parsed.trampolines,
                transform_anchors: &parsed.transform_anchors,
                transform_scripts: &parsed.transform_scripts,
                ffi_imports: &parsed.ffi_imports,
                ffi_preludes: &parsed.ffi_preludes,
                strings: parsed.strings.clone(),
                externs: MonoExterns::default(),
                traits: MonoTraits {
                    db: Some(&trait_db),
                    env: Some(&generic_env),
                },
                lang: parsed.lang.clone(),
                features: Default::default(),
            };
            let (mir1, r1) = monomorphize(&input);
            assert!(r1.is_empty(), "{r1:#?}");
            let text1 = MirPrinter::new(&parsed.defs, &parsed.names).program(&mir1);

            // Non-vacuity: two empty programs would compare equal too.
            for expected in [
                "ffi trait glue",
                "_ffi_cmp",
                "_ffi_eq",
                "bridge::OrdBridge for",
                "bridge::PartialEqBridge for",
            ] {
                assert!(
                    text1.contains(expected),
                    "resumed MIR lost `{expected}`:\n{text1}"
                );
            }
            assert_eq!(
                text0, text1,
                "resumed MIR differs from the original:\n=== original ===\n{text0}\n=== resumed ===\n{text1}"
            );
        });
    }

    /// An opaque container reachable only through another record's field has
    /// no import texture to trigger bridge discovery. Record closure at the
    /// queue fixed point must still synthesize its comparison glue before
    /// layouts and drop textures are emitted.
    #[test]
    fn opaque_drop_texture_discovers_nested_comparison_bridges() {
        let source = format!(
            r#"{CMP_TOWER}
            #[ffi(rust = "::std::collections::BTreeSet")]
            pub struct BTreeSet<T: Ord>;

            pub struct Key {{ value: i64 }}
            impl PartialEq for Key {{
                fn eq(self: Self, other: Self) -> bool {{ self.value == other.value }}
            }}
            impl Eq for Key {{}}
            impl PartialOrd for Key {{
                fn lt(self: Self, other: Self) -> bool {{ self.value < other.value }}
                fn le(self: Self, other: Self) -> bool {{ self.value <= other.value }}
                fn gt(self: Self, other: Self) -> bool {{ self.value > other.value }}
                fn ge(self: Self, other: Self) -> bool {{ self.value >= other.value }}
            }}
            impl Ord for Key {{
                fn cmp(self: Self, other: Self) -> Ordering {{
                    if self.value < other.value {{ Ordering::Less }} else {{
                        if self.value == other.value {{ Ordering::Equal }}
                        else {{ Ordering::Greater }}
                    }}
                }}
            }}

            pub struct Holder {{ set: BTreeSet<Key> }}
            pub fn keep(value: Holder) -> Holder {{ value }}"#
        );
        with_full(&source, |full| {
            assert!(
                full.ffi_imports.is_empty(),
                "the fixture has no import texture"
            );
            let entries: Vec<_> = full
                .ffi_trait_glue
                .iter()
                .map(|glue| full.symbol(glue.entry))
                .collect();
            assert!(entries.iter().any(|entry| entry.ends_with("_ffi_eq")));
            assert!(entries.iter().any(|entry| entry.ends_with("_ffi_cmp")));
            assert!(full.ffi_textures.iter().any(|texture| {
                texture.texture.contains("BTreeSet<") && texture.texture.contains("bridge::Bridge<")
            }));
        });
    }

    /// A `TraitCall` that selects a method-less compiler impl of an
    /// operator trait lowers to the intrinsic comparison — no call, no
    /// method instance, no `PartialOrd` symbol in the program.
    #[test]
    fn methodless_cmp_selection_lowers_intrinsically() {
        let source = format!(
            "{CMP_TOWER}
            fn minim<T: Ord>(a: T, b: T) -> T {{ if a < b {{ a }} else {{ b }} }}
            pub fn go(x: i64, y: i64) -> i64 {{ minim(x, y) }}"
        );
        let text = mir_text(&source);
        let inst = mir_item(&text, "_RIC5minimxE");
        assert!(
            inst.contains(" < ") && !text.contains("PartialOrd"),
            "expected an intrinsic `<` and no trait symbols:\n{text}"
        );
    }

    /// An operator is sugar for its trait's method: on a generic operand it
    /// is a call through the trait, which an instance at a number makes the
    /// built-in operation, and the method is callable by name on a number.
    #[test]
    fn operator_selection_lowers_intrinsically() {
        let text = mir_text(
            r#"#[lang("add")] #[sealed]
            pub trait Plus { fn add(self: Self, other: Self) -> Self; }
            impl Plus for i64 { }
            fn twice<T: Plus>(a: T) -> T { a + a }
            pub fn go(x: i64) -> i64 { twice(x).add(x) }"#,
        );
        for symbol in ["_RIC5twicexE", "_RC2go"] {
            let item = mir_item(&text, symbol);
            assert!(item.contains(" + "), "expected a built-in `+`:\n{item}");
        }
        assert!(!text.contains("Plus"), "no trait symbols:\n{text}");
    }

    /// `Ord::cmp` over a scalar synthesizes one private three-way helper
    /// per scalar: `if a < b { Less } else if a == b { Equal } else
    /// { Greater }`, returning the declared `Ordering`.
    #[test]
    fn ord_cmp_synthesizes_a_three_way_comparison() {
        let source = format!(
            "{CMP_TOWER}
            fn tw<T: Ord>(a: T, b: T) -> Ordering {{ a.cmp(b) }}
            pub fn go(x: i64, y: i64) -> Ordering {{ tw(x, y) }}"
        );
        let text = mir_text(&source);
        let inst = mir_item(&text, "_RIC2twxE");
        assert!(
            inst.contains("reussir.ord_cmp.i64"),
            "the instance must call the synthesized helper:\n{inst}"
        );
        let helper = mir_item(&text, "\"reussir.ord_cmp.i64\"");
        for needle in [
            " < ",
            " == ",
            "Ordering::#0",
            "Ordering::#1",
            "Ordering::#2",
        ] {
            assert!(helper.contains(needle), "missing {needle:?} in:\n{helper}");
        }
        assert!(
            !helper.starts_with("pub "),
            "the helper is package-private:\n{helper}"
        );
    }

    /// Method syntax on a scalar receiver dispatches through the builtin
    /// impl and lowers intrinsically at *check* time: `x.eq(y)` is the
    /// `Cmp` node, `x.cmp(y)` the let-bound three-way — no call, no
    /// synthesized helper in the program.
    #[test]
    fn scalar_method_syntax_lowers_intrinsically() {
        let source = format!(
            "{CMP_TOWER}
            pub fn m(x: i64, y: i64) -> bool {{ x.eq(y) }}
            pub fn t(x: i64, y: i64) -> Ordering {{ x.cmp(y) }}"
        );
        let text = mir_text(&source);
        let m = mir_item(&text, "_RC1m");
        assert!(
            m.contains(" == ") && !m.contains("Call"),
            "expected an inline intrinsic `==`:\n{m}"
        );
        let t = mir_item(&text, "_RC1t");
        assert!(
            t.contains(" < ") && t.contains("Ordering") && !text.contains("reussir.ord_cmp"),
            "expected an inline three-way, no synthesized helper:\n{t}"
        );
    }

    /// The mono-export set: private functions reachable from `pub` generic
    /// bodies — transitively through private generics — and nothing else.
    /// `pub` ground bodies do not seed (their code never leaves this package),
    /// and unreachable privates stay unexported.
    #[test]
    fn mono_exports_reach_through_generic_bodies() {
        let source = "
            fn deep(x: i64) -> i64 { x + 1 }
            fn mid<T : Num>(x: T) -> i64 { deep(2) }
            fn from_ground(x: i64) -> i64 { x + 3 }
            fn unreachable_helper(x: i64) -> i64 { x + 4 }
            fn local<T : Num>(x: T) -> T { x }
            pub fn api<T : Num>(x: T) -> i64 { mid(x) }
            pub fn ground(x: i64) -> i64 { from_ground(local(x)) + api(x) }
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
            let (full, reports) = monomorphize(&elab.mono_input());
            assert!(reports.is_empty(), "mono reports: {reports:#?}");
            let mut exported: Vec<&str> = full
                .functions
                .iter()
                .filter(|f| f.mono_exported)
                .map(|f| full.symbol(f.symbol))
                .collect();
            exported.sort_unstable();
            // `mid` and `deep` cross the boundary: `api<T>` → `mid<T>` →
            // `deep`. `from_ground` and `local<T>` do not (`pub` ground bodies
            // stay home), and the unreachable helper stays plain private.
            assert_eq!(exported, ["_RC4deep", "_RIC3midxE"], "{:?}", symbols(&full));
        });
    }

    /// Literals are arbitrary-precision end to end: extremes that the old
    /// `i64`-pinned parse panicked on (a full-range `u64`, `i64::MIN`) now
    /// survive, and folded negation makes `-128 : i8` a single in-range value.
    #[test]
    fn extreme_literals_fit_their_types() {
        with_full(
            "pub fn big() -> u64 { 18446744073709551615 } \
             pub fn min() -> i64 { -9223372036854775808 } \
             pub fn neg() -> i8 { -128 } \
             pub fn hex() -> u32 { 0xFFFF_FFFF } \
             pub fn bin() -> u8 { 0b1111_1111 }",
            |_| (),
        );
    }

    /// `-0.0` must stay a *runtime* negation: `FloatLit` is an exact decimal
    /// with no signed zero, so folding it would produce `+0.0` and flip, e.g.,
    /// the sign of `1.0 / -0.0`. Non-zero literals do fold.
    #[test]
    fn negative_zero_is_not_folded() {
        use crate::full::mir::print::Printer as MirPrinter;
        with_tcx(|tcx| {
            let interner = std::sync::Arc::new(reussir_syntax::new_threaded_interner());
            let parse = reussir_syntax::parse_with_interner(
                "pub fn nz() -> f64 { -0.0 } \
                 pub fn nn() -> f64 { -1.5 }",
                interner.clone(),
            );
            assert!(parse.ok(), "parse errors: {:#?}", parse.errors);
            let prog = surface::program(&parse.root);
            let elab = elaborate(tcx, &prog, &interner);
            assert!(!elab.has_errors(), "{:#?}", elab.reports);
            let (mir, reports) = monomorphize(&elab.mono_input());
            assert!(reports.is_empty(), "{reports:#?}");
            let text = MirPrinter::new(&elab.defs, elab.resolver).program(&mir);
            assert!(
                text.contains("-(0.0 : f64)"),
                "-0.0 must stay a runtime negation:\n{text}"
            );
            assert!(
                text.contains("-1.5 : f64") && !text.contains("-(1.5"),
                "non-zero literals must fold:\n{text}"
            );
        });
    }

    #[test]
    fn out_of_range_literals_are_diagnosed_not_panics() {
        let r = mono_reports("pub fn f() -> i8 { 128 }");
        assert!(
            r.iter().any(|m| m.contains("out of range for `i8`")),
            "{r:?}"
        );
        let r = mono_reports("pub fn f() -> u8 { -1 }");
        assert!(
            r.iter().any(|m| m.contains("out of range for `u8`")),
            "{r:?}"
        );
        let r = mono_reports("pub fn f() -> u64 { 18446744073709551616 }");
        assert!(
            r.iter().any(|m| m.contains("out of range for `u64`")),
            "{r:?}"
        );
        let r = mono_reports("pub fn f() -> f64 { 1e400 }");
        assert!(
            r.iter()
                .any(|m| m.contains("out of range for `f64`") && m.contains("infinity")),
            "{r:?}"
        );
        let r = mono_reports("pub fn f() -> f16 { 65520.0 }");
        assert!(
            r.iter().any(|m| m.contains("out of range for `f16`")),
            "{r:?}"
        );
        // Well inside the range: no diagnostics.
        assert!(mono_reports("pub fn f() -> f16 { 65504.0 }").is_empty());
    }

    /// **Resumability**: serialize the elaborated HIR, parse it back into a
    /// `Parsed` (which carries no `Elaborator`, only functions + records +
    /// trampoline roots), monomorphize *that*, and check it yields exactly the
    /// MIR the original elaboration does. This is what "the parsed HIR can be
    /// monomorphized" means.
    #[test]
    fn parsed_hir_monomorphizes_to_the_same_mir() {
        use crate::full::mir::print::Printer as MirPrinter;
        use crate::semi::hir::build::parse_program;
        use crate::semi::hir::print::Printer as HirPrinter;

        let source = "pub struct Pair { a: i32, b: i32 } \
                      fn id<T>(x: T) -> T { x } \
                      pub fn mk(x: i32, y: i32) -> Pair { id(Pair { a: x, b: y }) }";
        with_tcx(|tcx| {
            let interner = std::sync::Arc::new(reussir_syntax::new_threaded_interner());
            let parse = reussir_syntax::parse_with_interner(source, interner.clone());
            assert!(parse.ok(), "{:#?}", parse.errors);
            let prog = surface::program(&parse.root);
            let elab = elaborate(tcx, &prog, &interner);
            assert!(!elab.has_errors(), "{:#?}", elab.reports);

            // Monomorphize the original elaboration.
            let mut input = elab.mono_input();
            input.drop_order = Some(crate::drop_order::DropOrder::Backward);
            let (mir0, r0) = monomorphize(&input);
            assert!(r0.is_empty(), "{r0:#?}");
            let text0 = MirPrinter::new(&elab.defs, elab.resolver).program(&mir0);

            // Serialize the HIR, parse it back, and monomorphize *that*.
            let strings = elab.strings.entries();
            let hir_text = HirPrinter::new(&elab.defs, elab.resolver)
                .with_drop_order(input.drop_order)
                .with_transform_metadata(&elab.transform_anchors, &elab.transform_scripts)
                .with_ffi_metadata(&elab.ffi_preludes, &elab.ffi_imports)
                .program(&elab.elaborated, &strings, &elab.records, &elab.trampolines);
            let parsed = parse_program(tcx, &hir_text).expect("re-parse HIR");
            let input = MonoInput {
                drop_order: parsed.drop_order,
                tcx,
                defs: &parsed.defs,
                resolver: &parsed.names,
                elaborated: &parsed.funcs,
                records: &parsed.records,
                trampolines: &parsed.trampolines,
                transform_anchors: &parsed.transform_anchors,
                transform_scripts: &parsed.transform_scripts,
                ffi_imports: &parsed.ffi_imports,
                ffi_preludes: &parsed.ffi_preludes,
                strings: parsed.strings.clone(),
                externs: MonoExterns::default(),
                traits: MonoTraits::default(),
                lang: Default::default(),
                features: Default::default(),
            };
            let (mir1, r1) = monomorphize(&input);
            assert_eq!(
                mir1.drop_order,
                Some(crate::drop_order::DropOrder::Backward)
            );
            assert!(r1.is_empty(), "{r1:#?}");
            let text1 = MirPrinter::new(&parsed.defs, &parsed.names).program(&mir1);

            assert_eq!(
                text0, text1,
                "resumed MIR differs from the original:\n=== original ===\n{text0}\n=== resumed ===\n{text1}"
            );
        });
    }

    /// `TraitCall` resolution at instance time, through a chain: the root
    /// instantiation grounds `Self = Box<P>`, selection commits to the
    /// generic impl, whose method body holds another `TraitCall` that
    /// grounds to `Self = P` — two hops of coherent static dispatch, no
    /// dictionaries anywhere in the MIR.
    #[test]
    fn trait_calls_resolve_at_instance_time() {
        use crate::full::mir::print::Printer as MirPrinter;
        let source = "pub trait Show { fn show(self: Self) -> i64; }\n\
                      pub struct P { pub x: i64 }\n\
                      pub struct Box<T> { pub v: T }\n\
                      impl Show for P { fn show(self: Self) -> i64 { self.x } }\n\
                      impl<T: Show> Show for Box<T> { fn show(self: Self) -> i64 { self.v.show() } }\n\
                      fn describe<T: Show>(x: T) -> i64 { x.show() }\n\
                      pub fn run(p: P) -> i64 { describe(p) + describe(Box { v: p }) }";
        with_tcx(|tcx| {
            let interner = std::sync::Arc::new(reussir_syntax::new_threaded_interner());
            let parse = reussir_syntax::parse_with_interner(source, interner.clone());
            assert!(parse.ok(), "{:#?}", parse.errors);
            let prog = surface::program(&parse.root);
            let elab = elaborate(tcx, &prog, &interner);
            assert!(!elab.has_errors(), "{:#?}", elab.reports);
            let (mir, reports) = monomorphize(&elab.mono_input());
            assert!(reports.is_empty(), "{reports:#?}");
            let text = MirPrinter::new(&elab.defs, elab.resolver).program(&mir);
            assert!(!text.contains("poison"), "unresolved trait call:\n{text}");
            // Both impl-method instances were emitted (the mangled names
            // carry the `Show` path segment).
            assert!(text.contains("4Show"), "impl methods missing:\n{text}");
        });
    }

    /// **Resumability, trait edition**: the twin of
    /// [`parsed_hir_monomorphizes_to_the_same_mir`] over a trait-using
    /// program. The parsed dump rebuilds its trait tables via
    /// [`Parsed::rebuild_traits`] and must reach byte-identical MIR.
    ///
    /// [`Parsed::rebuild_traits`]: crate::semi::hir::build::Parsed::rebuild_traits
    #[test]
    fn trait_calls_resume_from_parsed_hir() {
        use crate::full::mir::print::Printer as MirPrinter;
        use crate::semi::hir::build::parse_program;
        use crate::semi::hir::print::Printer as HirPrinter;

        let source = "pub trait Show { fn show(self: Self) -> i64; }\n\
                      pub struct P { pub x: i64 }\n\
                      pub struct Box<T> { pub v: T }\n\
                      impl Show for P { fn show(self: Self) -> i64 { self.x } }\n\
                      impl<T: Show> Show for Box<T> { fn show(self: Self) -> i64 { self.v.show() } }\n\
                      fn describe<T: Show>(x: T) -> i64 { x.show() }\n\
                      pub fn run(p: P) -> i64 { describe(p) + describe(Box { v: p }) }";
        with_tcx(|tcx| {
            let interner = std::sync::Arc::new(reussir_syntax::new_threaded_interner());
            let parse = reussir_syntax::parse_with_interner(source, interner.clone());
            assert!(parse.ok(), "{:#?}", parse.errors);
            let prog = surface::program(&parse.root);
            let elab = elaborate(tcx, &prog, &interner);
            assert!(!elab.has_errors(), "{:#?}", elab.reports);

            let (mir0, r0) = monomorphize(&elab.mono_input());
            assert!(r0.is_empty(), "{r0:#?}");
            let text0 = MirPrinter::new(&elab.defs, elab.resolver).program(&mir0);

            let strings = elab.strings.entries();
            let bounds = elab.bound_names();
            let (traits, impls) =
                crate::semi::hir::trait_texts(&elab.traits, &elab.defs, elab.resolver);
            let hir_text = HirPrinter::new(&elab.defs, elab.resolver)
                .with_bounds(&bounds)
                .with_traits(&traits, &impls)
                .program(&elab.elaborated, &strings, &elab.records, &elab.trampolines);
            let mut parsed = parse_program(tcx, &hir_text).expect("re-parse HIR");
            let trait_db = parsed.rebuild_traits(tcx);
            let generic_env = parsed.rebuild_generic_env(&trait_db);
            let input = MonoInput {
                drop_order: parsed.drop_order,
                tcx,
                defs: &parsed.defs,
                resolver: &parsed.names,
                elaborated: &parsed.funcs,
                records: &parsed.records,
                trampolines: &parsed.trampolines,
                transform_anchors: &parsed.transform_anchors,
                transform_scripts: &parsed.transform_scripts,
                ffi_imports: &parsed.ffi_imports,
                ffi_preludes: &parsed.ffi_preludes,
                strings: parsed.strings.clone(),
                externs: MonoExterns::default(),
                traits: MonoTraits {
                    db: Some(&trait_db),
                    env: Some(&generic_env),
                },
                lang: Default::default(),
                features: Default::default(),
            };
            let (mir1, r1) = monomorphize(&input);
            assert!(r1.is_empty(), "{r1:#?}");
            let text1 = MirPrinter::new(&parsed.defs, &parsed.names).program(&mir1);

            assert_eq!(
                text0, text1,
                "resumed MIR differs from the original:\n=== original ===\n{text0}\n=== resumed ===\n{text1}"
            );
        });
    }

    /// A trait-using dump monomorphized *without* rebuilt trait tables is a
    /// spanned diagnostic (and poison), never a panic.
    #[test]
    fn trait_calls_without_tables_report() {
        use crate::semi::hir::build::parse_program;
        use crate::semi::hir::print::Printer as HirPrinter;

        let source = "pub trait Show { fn show(self: Self) -> i64; }\n\
                      pub struct P { pub x: i64 }\n\
                      pub struct Box<T> { pub v: T }\n\
                      impl Show for P { fn show(self: Self) -> i64 { self.x } }\n\
                      impl<T: Show> Show for Box<T> { fn show(self: Self) -> i64 { self.v.show() } }\n\
                      fn describe<T: Show>(x: T) -> i64 { x.show() }\n\
                      pub fn run(p: P) -> i64 { describe(p) + describe(Box { v: p }) }";
        with_tcx(|tcx| {
            let interner = std::sync::Arc::new(reussir_syntax::new_threaded_interner());
            let parse = reussir_syntax::parse_with_interner(source, interner.clone());
            assert!(parse.ok(), "{:#?}", parse.errors);
            let prog = surface::program(&parse.root);
            let elab = elaborate(tcx, &prog, &interner);
            assert!(!elab.has_errors(), "{:#?}", elab.reports);
            let strings = elab.strings.entries();
            let bounds = elab.bound_names();
            let (traits, impls) =
                crate::semi::hir::trait_texts(&elab.traits, &elab.defs, elab.resolver);
            let hir_text = HirPrinter::new(&elab.defs, elab.resolver)
                .with_bounds(&bounds)
                .with_traits(&traits, &impls)
                .program(&elab.elaborated, &strings, &elab.records, &elab.trampolines);
            let parsed = parse_program(tcx, &hir_text).expect("re-parse HIR");
            let input = MonoInput {
                drop_order: parsed.drop_order,
                tcx,
                defs: &parsed.defs,
                resolver: &parsed.names,
                elaborated: &parsed.funcs,
                records: &parsed.records,
                trampolines: &parsed.trampolines,
                transform_anchors: &parsed.transform_anchors,
                transform_scripts: &parsed.transform_scripts,
                ffi_imports: &parsed.ffi_imports,
                ffi_preludes: &parsed.ffi_preludes,
                strings: parsed.strings.clone(),
                externs: MonoExterns::default(),
                traits: MonoTraits::default(),
                lang: Default::default(),
                features: Default::default(),
            };
            let (_, reports) = monomorphize(&input);
            assert!(
                reports
                    .iter()
                    .any(|r| r.message.contains("carries no trait tables")),
                "{reports:#?}"
            );
        });
    }

    /// **End-to-end pipeline over a large program.** A single source covering
    /// value records, projections, a recursive `enum` + `match`, polymorphic
    /// functions, and the full modality machinery (a `[regional]` record with an
    /// in-place `[field]` link, `regional` functions, `[flex]` results, and a
    /// `regional { .. }` region) is driven through every textual stage:
    ///
    ///   parse → semi-elaborate → print HIR → parse HIR
    ///        → resume into full elaboration (monomorphize) → print MIR → parse MIR
    ///
    /// Each textual IR is round-tripped (print → parse → print) to prove it is
    /// stable, and the MIR reached by *resuming a parsed HIR* is checked to be
    /// byte-for-byte identical to the MIR from the original elaboration.
    #[test]
    fn large_program_survives_the_full_pipeline() {
        use crate::full::mir::build::parse_program as parse_mir;
        use crate::full::mir::print::Printer as MirPrinter;
        use crate::semi::hir::build::parse_program as parse_hir;
        use crate::semi::hir::print::Printer as HirPrinter;

        let source = r#"
            pub struct Pair { a: i32, b: i32 }
            pub struct Point { x: i32, y: i32 }

            fn id<T>(x: T) -> T { x }
            fn sum(p: Pair) -> i32 { p.a + p.b }
            fn shift(p: Point, d: i32) -> Point { Point { x: p.x + d, y: p.y + d } }

            enum List<T> { Nil, Cons(T, List<T>) }
            fn head_or<T>(xs: List<T>, d: T) -> T {
                match xs {
                    List::Nil => d,
                    List::Cons(x, rest) => x
                }
            }

            struct [regional] TestCell<T> { v: T, next: [field] TestCell<T> }

            regional fn fresh<T>(x: T) -> [flex] TestCell<T> { TestCell { v: x, next: Nullable::Null } }

            regional fn loop_back(seed: i32) -> i32 {
                let c = TestCell { v: seed, next: Nullable::Null };
                c->next := Nullable::NonNull(c);
                c.v
            }

            pub fn mk(x: i32, y: i32) -> Pair { id(Pair { a: x, b: y }) }

            pub fn run(n: i32) -> i32 {
                let p = mk(n, n);
                let q = shift(Point { x: n, y: n }, 1);
                let s = head_or(List::Cons(n, List::Nil), 0);
                regional { loop_back(sum(p) + q.x + s) }
            }"#;

        with_tcx(|tcx| {
            // ----- parse + semi-elaborate -----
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

            // ----- print HIR + round-trip it through the parser -----
            let strings = elab.strings.entries();
            let hir_text = HirPrinter::new(&elab.defs, elab.resolver)
                .with_transform_metadata(&elab.transform_anchors, &elab.transform_scripts)
                .with_ffi_metadata(&elab.ffi_preludes, &elab.ffi_imports)
                .program(&elab.elaborated, &strings, &elab.records, &elab.trampolines);
            let hir = parse_hir(tcx, &hir_text).expect("re-parse HIR");
            let hir_text2 = HirPrinter::new(&hir.defs, &hir.names)
                .with_transform_metadata(&hir.transform_anchors, &hir.transform_scripts)
                .with_ffi_metadata(&hir.ffi_preludes, &hir.ffi_imports)
                .program(&hir.funcs, &hir.strings, &hir.records, &hir.trampolines);
            assert_eq!(
                hir_text, hir_text2,
                "HIR round-trip mismatch\n=== printed ===\n{hir_text}\n=== reparsed ===\n{hir_text2}"
            );

            // ----- resume the *parsed* HIR into full elaboration -----
            let resumed_input = MonoInput {
                drop_order: hir.drop_order,
                tcx,
                defs: &hir.defs,
                resolver: &hir.names,
                elaborated: &hir.funcs,
                records: &hir.records,
                trampolines: &hir.trampolines,
                transform_anchors: &hir.transform_anchors,
                transform_scripts: &hir.transform_scripts,
                ffi_imports: &hir.ffi_imports,
                ffi_preludes: &hir.ffi_preludes,
                strings: hir.strings.clone(),
                externs: MonoExterns::default(),
                traits: MonoTraits::default(),
                lang: Default::default(),
                features: Default::default(),
            };
            let (mir_resumed, r_resumed) = monomorphize(&resumed_input);
            assert!(r_resumed.is_empty(), "resumed mono reports: {r_resumed:#?}");
            let mir_text = MirPrinter::new(&hir.defs, &hir.names).program(&mir_resumed);

            // The resumed MIR must equal the MIR of the original elaboration.
            let (mir_orig, r_orig) = monomorphize(&elab.mono_input());
            assert!(r_orig.is_empty(), "original mono reports: {r_orig:#?}");
            let mir_text_orig = MirPrinter::new(&elab.defs, elab.resolver).program(&mir_orig);
            assert_eq!(
                mir_text_orig, mir_text,
                "resuming a parsed HIR produced different MIR\n=== from original elab ===\n{mir_text_orig}\n=== from parsed HIR ===\n{mir_text}"
            );

            // ----- print MIR + round-trip it through the parser -----
            let mir = parse_mir(tcx, &mir_text).expect("re-parse MIR");
            let mir_text2 = MirPrinter::new(&mir.defs, &mir.names).program(&mir.program);
            assert_eq!(
                mir_text, mir_text2,
                "MIR round-trip mismatch\n=== printed ===\n{mir_text}\n=== reparsed ===\n{mir_text2}"
            );

            // Sanity: the public roots and the eagerly-emitted non-generic
            // functions all made it into the final MIR.
            let syms: Vec<String> = mir_resumed
                .functions
                .iter()
                .map(|f| mir_resumed.symbol(f.symbol).to_string())
                .collect();
            for root in ["mk", "run", "sum", "shift", "loop_back"] {
                assert!(
                    syms.iter().any(|s| s.contains(root)),
                    "expected `{root}` in the emitted MIR, got: {syms:#?}"
                );
            }
        });
    }

    fn is_ground(ty: Ty<'_>) -> bool {
        match *ty.kind() {
            TyKind::Generic(_) | TyKind::Assoc { .. } | TyKind::Hole(_) => false,
            TyKind::Record { args, .. } => args.iter().all(|&a| is_ground(a)),
            TyKind::Closure { params, ret } => {
                params.iter().all(|&p| is_ground(p)) && is_ground(ret)
            }
            TyKind::Nullable(inner) => is_ground(inner),
            TyKind::Cell { elem: inner, .. } => is_ground(inner),
            TyKind::Arc(inner) | TyKind::ConstSeq(inner) => is_ground(inner),
            TyKind::Ptr { space, .. } => is_ground(space),
            TyKind::DevArray {
                elem, placement, ..
            } => is_ground(elem) && is_ground(placement),
            TyKind::Future(ps) | TyKind::Tuple(ps) => ps.iter().all(|&p| is_ground(p)),
            TyKind::Array { elem, .. } | TyKind::Tensor { elem, .. } => is_ground(elem),
            _ => true,
        }
    }

    /// The immediate sub-expressions of a MIR node (decision-tree arms aside).
    fn children<'tcx>(e: &mir::Expr<'tcx>) -> Vec<&'tcx mir::Expr<'tcx>> {
        use mir::ExprKind::*;
        match e.kind {
            ArrayOp { args, .. } | TensorOp { args, .. } => args.iter().collect(),
            GlobalStr(_) | ConstChar(_) | ConstInt(_) | ConstFloat(_) | ConstBool(_)
            | ConstSeq(_) | TypeOffset(_) | Var(_) | Poison => vec![],
            Negate(x) | Not(x) | Cast(x, _) | RegionRun(x) | Proj(x, _) => vec![x],
            Arith(l, _, r) | Cmp(l, _, r) | Assign(l, _, r) => vec![l, r],
            If(c, t, f) => vec![c, t, f],
            While {
                initial,
                condition,
                body,
                ..
            } => vec![initial, condition, body],
            Let { value, .. } => vec![value],
            Seq(es) | Tuple(es) => es.iter().collect(),
            Launch { args, .. }
            | Call { args, .. }
            | Ctor { args, .. }
            | Variant { args, .. }
            | Intrinsic { args, .. } => args.iter().collect(),
            NullableCall(opt) => opt.into_iter().collect(),
            ClosureCall { target, args } => std::iter::once(target).chain(args.iter()).collect(),
            Closure(c) | Async(c) => vec![c.body],
            Match(scrut, _) => vec![scrut],
        }
    }

    fn assert_ground(e: &mir::Expr<'_>) {
        assert!(is_ground(e.ty), "non-ground expr type: {:?}", e.ty);
        for child in children(e) {
            assert_ground(child);
        }
    }

    #[test]
    fn emits_every_non_generic_function_even_if_uncalled() {
        // `never_called` is dead, yet still emitted (DCE is the backend's job).
        let src = r#"
            pub fn used(n: i32) -> i32 { n }
            fn never_called(n: i32) -> i32 { n }
        "#;
        with_full(src, |full| {
            let syms = symbols(full);
            assert!(syms.contains(&"_RC4used".to_string()), "{syms:?}");
            assert!(syms.contains(&"_RC12never_called".to_string()), "{syms:?}");
        });
    }

    #[test]
    fn instantiates_a_generic_at_each_use() {
        // `id<T>` is emitted once per distinct instantiation; calls are by symbol.
        let src = r#"
            fn id<T>(x: T) -> T { x }
            pub fn use_i32(n: i32) -> i32 { id(n) }
            pub fn use_bool(b: bool) -> bool { id(b) }
        "#;
        with_full(src, |full| {
            let syms = symbols(full);
            assert!(syms.contains(&"_RIC2idlE".to_string()), "{syms:?}");
            assert!(syms.contains(&"_RIC2idbE".to_string()), "{syms:?}");
            assert!(syms.contains(&"_RC7use_i32".to_string()), "{syms:?}");
            assert!(syms.contains(&"_RC8use_bool".to_string()), "{syms:?}");
            let mut sorted = syms.clone();
            sorted.dedup();
            assert_eq!(sorted.len(), syms.len(), "duplicate instances: {syms:?}");
        });
    }

    #[test]
    fn transform_anchor_marks_each_generic_instance() {
        let src = r#"
            #[transform_anchor]
            fn id<T>(x: T) -> T { x }
            pub fn use_i32(n: i32) -> i32 { id(n) }
            pub fn use_bool(b: bool) -> bool { id(b) }
            transform [{ transform.yield }];
        "#;
        with_full(src, |full| {
            assert_eq!(
                full.functions
                    .iter()
                    .filter(|function| function.transform_anchor)
                    .count(),
                2
            );
            assert_eq!(full.transform_scripts.len(), 1);
            assert_eq!(full.transform_scripts[0].body, "{ transform.yield }");
        });
    }

    #[test]
    fn bodies_are_ground_after_monomorphization() {
        let src = r#"
            fn id<T>(x: T) -> T { x }
            pub fn use_i32(n: i32) -> i32 { id(n) }
        "#;
        with_full(src, |full| {
            for func in &full.functions {
                if let Some(body) = func.body {
                    assert_ground(body);
                }
                for p in &func.params {
                    assert!(
                        is_ground(p.ty),
                        "non-ground param in {}",
                        full.symbol(func.symbol)
                    );
                }
            }
        });
    }

    #[test]
    fn calls_are_resolved_to_callee_symbols() {
        // The MIR dispatches by interned symbol: the body of `use_i32` calls the
        // ground `id<i32>` instance directly by its mangled name.
        let src = r#"
            fn id<T>(x: T) -> T { x }
            pub fn use_i32(n: i32) -> i32 { id(n) }
        "#;
        with_full(src, |full| {
            let user = full
                .functions
                .iter()
                .find(|f| full.symbol(f.symbol) == "_RC7use_i32")
                .expect("use_i32 emitted");
            let body = user.body.expect("use_i32 has a body");
            // A one-statement block collapses to the statement, so the body is
            // the `id(n)` call directly.
            let mir::ExprKind::Call { callee, .. } = body.kind else {
                panic!("expected a Call body, got {:?}", body.kind);
            };
            assert_eq!(full.symbol(callee), "_RIC2idlE");
        });
    }

    #[test]
    fn multiple_type_params_instantiate_per_ordering() {
        let src = r#"
            fn pick<A, B>(a: A, b: B) -> A { a }
            fn use_ib(n: i32, b: bool) -> i32 { pick(n, b) }
            fn use_bi(b: bool, n: i32) -> bool { pick(b, n) }
        "#;
        with_full(src, |full| {
            let syms = symbols(full);
            assert!(syms.contains(&"_RIC4picklbE".to_string()), "{syms:?}");
            assert!(syms.contains(&"_RIC4pickblE".to_string()), "{syms:?}");
            let picks = syms.iter().filter(|s| s.contains("pick")).count();
            assert_eq!(picks, 2, "{syms:?}");
        });
    }

    #[test]
    fn permuting_type_params_terminates() {
        let src = r#"
            fn swap<A, B>(a: A, b: B) -> i32 { swap(b, a) }
            fn main(n: i32, b: bool) -> i32 { swap(n, b) }
        "#;
        with_full(src, |full| {
            let syms = symbols(full);
            assert!(syms.contains(&"_RIC4swaplbE".to_string()), "{syms:?}");
            assert!(syms.contains(&"_RIC4swapblE".to_string()), "{syms:?}");
            let swaps = syms.iter().filter(|s| s.contains("swap")).count();
            assert_eq!(swaps, 2, "{syms:?}");
        });
    }

    #[test]
    fn mutual_recursion_at_fixed_type_terminates() {
        let src = r#"
            fn ping<T>(x: T) -> i32 { pong(x) }
            fn pong<T>(x: T) -> i32 { ping(x) }
            fn main(n: i32) -> i32 { ping(n) }
        "#;
        with_full(src, |full| {
            let syms = symbols(full);
            assert!(syms.contains(&"_RIC4pinglE".to_string()), "{syms:?}");
            assert!(syms.contains(&"_RIC4ponglE".to_string()), "{syms:?}");
        });
    }

    #[test]
    fn monomorphic_recursion_terminates() {
        let src = r#"
            fn rec(n: i32) -> i32 { rec(n) }
            fn main(n: i32) -> i32 { rec(n) }
        "#;
        with_full(src, |full| {
            let syms = symbols(full);
            assert!(syms.contains(&"_RC3rec".to_string()), "{syms:?}");
        });
    }

    #[test]
    #[should_panic(expected = "recursion limit")]
    fn detects_polymorphic_recursion() {
        let src = r#"
            struct Wrap<T> { value: T }
            fn rec<T>(x: T) -> i32 { rec(Wrap { value: x }) }
            fn main(n: i32) -> i32 { rec(n) }
        "#;
        with_full(src, |_| {});
    }

    #[test]
    #[should_panic(expected = "recursion limit")]
    fn detects_polymorphic_recursion_in_one_of_several_params() {
        let src = r#"
            struct Wrap<T> { value: T }
            fn rec2<A, B>(a: A, b: B) -> i32 { rec2(Wrap { value: a }, b) }
            fn main(n: i32, b: bool) -> i32 { rec2(n, b) }
        "#;
        with_full(src, |_| {});
    }

    #[test]
    #[should_panic(expected = "recursion limit")]
    fn detects_mutual_polymorphic_recursion() {
        let src = r#"
            struct Wrap<T> { value: T }
            fn ping<T>(x: T) -> i32 { pong(Wrap { value: x }) }
            fn pong<T>(x: T) -> i32 { ping(Wrap { value: x }) }
            fn main(n: i32) -> i32 { ping(n) }
        "#;
        with_full(src, |_| {});
    }

    #[test]
    fn flex_generic_accepts_regional_instantiation() {
        // `foo<T>(bar: [flex] T)` requires T to be regional; instantiating it at a
        // regional record is accepted (no diagnostic).
        let src = r#"
            struct [regional] TestCell<T> { v: T, next: [field] TestCell<T> }
            regional fn foo<T>(bar: [flex] T) -> i32 { 0 }
            regional fn use_ok(c: [flex] TestCell<i32>) -> i32 { foo(c) }
        "#;
        with_full(src, |full| {
            let syms = symbols(full);
            assert!(syms.iter().any(|s| s.contains("foo")), "{syms:?}");
        });
    }

    #[test]
    fn flex_generic_rejects_non_regional_instantiation() {
        // The same `[flex] T` parameter instantiated at a value record is rejected
        // at the call boundary — only regional records may be flex.
        let src = r#"
            struct [regional] TestCell<T> { v: T, next: [field] TestCell<T> }
            struct Pair { a: i32 }
            regional fn foo<T>(bar: [flex] T) -> i32 { 0 }
            regional fn use_bad(p: Pair) -> i32 { foo(p) }
        "#;
        with_tcx(|tcx| {
            let interner = std::sync::Arc::new(reussir_syntax::new_threaded_interner());
            let parse = reussir_syntax::parse_with_interner(src, interner.clone());
            assert!(parse.ok(), "parse errors: {:#?}", parse.errors);
            let prog = surface::program(&parse.root);
            let elab = elaborate(tcx, &prog, &interner);
            assert!(
                !elab.has_errors(),
                "elaboration errors: {:#?}",
                elab.reports
            );
            let (_full, reports) = monomorphize(&elab.mono_input());
            assert!(
                reports
                    .iter()
                    .any(|r| r.message.contains("regional record")),
                "expected a regionality diagnostic, got {reports:#?}"
            );
        });
    }

    #[test]
    fn arc_generic_rejects_non_box_instantiation() {
        // `ty_eval` defers a generic `Arc` inner; a trampoline's explicit type
        // arguments are the first point where it grounds. `Arc<i32>` and
        // `Arc<Cell<i32>>` must be rejected here — `Arc` takes only a shared
        // rc box (a `[shared]` record, an array, or a closure).
        let src = r#"
            fn passthrough<T>(a: Arc<T>) -> Arc<T> { a }
            extern "C" trampoline "bad_scalar" = passthrough<i32>;
            extern "C" trampoline "bad_cell" = passthrough<Cell<i32>>;
        "#;
        let reports = mono_reports(src);
        assert!(
            reports.iter().any(|m| m.contains(
                "grounds an `Arc` inner type that is not a `[shared]` record, \
                 array, closure, or built-in integer (not an rc box)"
            )),
            "{reports:#?}"
        );
        assert!(
            reports.iter().any(|m| m.contains(
                "grounds an `Arc` inner type that is not a `[shared]` record, \
                 array, closure, or built-in integer (a cell)"
            )),
            "{reports:#?}"
        );
    }

    #[test]
    fn arc_generic_rejects_non_sync_instantiation() {
        // The kind is admissible (a `[shared]` record) but the contents are
        // not `Sync`: `S` holds a `[value]` record with a plain box, and the
        // members of a `[value]` record do not lift. Semi defers the generic
        // inner; grounding it here is the backstop. A `[shared]` record
        // member lifts, so `Wrap` and `List<i32>` are accepted.
        let src = r#"
            struct Q { x: i64 }
            struct [value] V { q: Q }
            struct S { p: V }
            struct Wrap { q: Q }
            enum List<T> { Nil, Cons(T, List<T>) }
            fn passthrough<T>(a: Arc<T>) -> Arc<T> { a }
            extern "C" trampoline "bad_s" = passthrough<S>;
            extern "C" trampoline "ok_wrap" = passthrough<Wrap>;
            extern "C" trampoline "ok_list" = passthrough<List<i32>>;
        "#;
        let reports = mono_reports(src);
        assert!(
            reports.iter().any(
                |m| m.contains("grounds an `Arc` whose contents are not `Sync`")
                    && m.contains("member `p.q`")
            ),
            "{reports:#?}"
        );
        assert_eq!(reports.len(), 1, "{reports:#?}");
    }

    #[test]
    fn arc_generic_instance_reads_a_type_parameter_member_as_written() {
        // `head` reads `Cons.0` at `T`. In `head<List<i64>>` the box below
        // the `Arc` is atomic, and `T` is the plain `List<i64>`.
        let src = r#"
            pub enum List<T> { Nil, Cons(T, List<T>) }
            fn head<T>(l: Arc<List<T>>, d: T) -> T {
                match l { List::Nil => d, List::Cons(h, _) => h }
            }
            pub fn test(l: Arc<List<List<i64>>>, d: List<i64>) -> List<i64> { head(l, d) }
        "#;
        let reports = mono_reports(src);
        assert!(
            reports.iter().any(|m| m.contains(
                "the instantiation `head<List<i64>>` grounds an `Arc` whose contents are \
                 not `Sync`: member `Cons.0` of `Arc<List<T>>` has the type `T`, which does \
                 not lift in generic code; here `T` is `List<i64>`, and it is a plain \
                 `[shared]` rc box whose refcount is not atomic\n\
                 note: use `Arc<List<i64>>` for `T`"
            )),
            "{reports:#?}"
        );
        assert_eq!(reports.len(), 1, "{reports:#?}");
    }

    #[test]
    fn arc_generic_instance_checks_each_form_of_a_parameter_member() {
        const DECLS: &str = r#"
            struct Label { id: i64 }
            enum List<T> { Nil, Cons(T, List<T>) }
            enum Opt<T> { None, Some(T) }
        "#;
        // Each case has one instance that binds the member to the plain
        // `Label`, and one that binds it to a type that is `Sync` as written.
        let cases = [
            // Below `Nullable`.
            (
                r#"
                struct Slot<T> { v: Nullable<T> }
                fn get<T>(s: Arc<Slot<T>>) -> Nullable<T> { s.v }
                fn bad(s: Arc<Slot<Label>>) -> Nullable<Label> { get(s) }
                fn good(s: Arc<Slot<Arc<Label>>>) -> Nullable<Arc<Label>> { get(s) }
                "#,
                "`get<Label>` grounds an `Arc` whose contents are not `Sync`: \
                 member `v` of `Arc<Slot<T>>` has the type `T`",
            ),
            // Through a member that lifts.
            (
                r#"
                struct W<T> { x: Opt<T> }
                fn get<T>(w: Arc<W<T>>, d: T) -> T {
                    match w.x { Opt::Some(v) => v, Opt::None => d }
                }
                fn bad(w: Arc<W<Label>>, d: Label) -> Label { get(w, d) }
                fn good(w: Arc<W<i64>>, d: i64) -> i64 { get(w, d) }
                "#,
                "`get<Label>` grounds an `Arc` whose contents are not `Sync`: \
                 member `x.Some.0` of `Arc<W<T>>` has the type `T`",
            ),
            // An associated type.
            (
                r#"
                trait Fam { type Out; }
                impl Fam for i64 { type Out = Label; }
                impl Fam for i32 { type Out = Arc<Label>; }
                fn head<F: Fam>(f: F, l: Arc<List<F::Out>>, d: F::Out) -> F::Out {
                    match l { List::Nil => d, List::Cons(h, _) => h }
                }
                fn bad(x: i64, l: Arc<List<Label>>, d: Label) -> Label { head(x, l, d) }
                fn good(x: i32, l: Arc<List<Arc<Label>>>, d: Arc<Label>) -> Arc<Label> {
                    head(x, l, d)
                }
                "#,
                "`head<i64>` grounds an `Arc` whose contents are not `Sync`: \
                 member `Cons.0` of `Arc<List<F::Out>>` has the type `F::Out`",
            ),
            // An impl generic.
            (
                r#"
                struct [value] Reader<T> { d: T }
                impl<T> Reader<T> {
                    fn head(self: Self, l: Arc<List<T>>) -> T {
                        match l { List::Nil => self.d, List::Cons(h, _) => h }
                    }
                }
                fn bad(l: Arc<List<Label>>, d: Label) -> Label { Reader<Label>{ d: d }.head(l) }
                fn good(l: Arc<List<i64>>) -> i64 { Reader<i64>{ d: 0 }.head(l) }
                "#,
                "head<Label>` grounds an `Arc` whose contents are not `Sync`: \
                 member `Cons.0` of `Arc<List<T>>` has the type `T`",
            ),
            // A generic of a trait method.
            (
                r#"
                trait Tr { fn head<T>(self: Self, l: Arc<List<T>>, d: T) -> T; }
                impl Tr for i64 {
                    fn head<T>(self: Self, l: Arc<List<T>>, d: T) -> T {
                        match l { List::Nil => d, List::Cons(h, _) => h }
                    }
                }
                fn bad(l: Arc<List<Label>>, d: Label) -> Label { let k: i64 = 1; k.head(l, d) }
                fn good(l: Arc<List<i64>>) -> i64 { let k: i64 = 1; k.head(l, 0) }
                "#,
                "head<Label>` grounds an `Arc` whose contents are not `Sync`: \
                 member `Cons.0` of `Arc<List<T>>` has the type `T`",
            ),
            // A record member that the declaration writes below an `Arc`.
            (
                r#"
                struct Holder<T> { l: Arc<List<T>> }
                fn first<T>(h: Holder<T>, d: T) -> T {
                    match h { Holder { l: List::Cons(x, _) } => x, _ => d }
                }
                fn bad(h: Holder<Label>, d: Label) -> Label { first(h, d) }
                fn good(h: Holder<i64>) -> i64 { first(h, 0) }
                "#,
                "`first<Label>` grounds an `Arc` whose contents are not `Sync`: \
                 member `Cons.0` of `Arc<List<T>>` has the type `T`",
            ),
            // The same member, read with a chain of projections.
            (
                r#"
                struct Bx<T> { v: T }
                struct Holder<T> { b: Arc<Bx<T>> }
                fn first<T>(h: Holder<T>) -> T { h.b.v }
                fn bad(h: Holder<Label>) -> Label { first(h) }
                fn good(h: Holder<i64>) -> i64 { first(h) }
                "#,
                "`first<Label>` grounds an `Arc` whose contents are not `Sync`: \
                 member `v` of `Arc<Bx<T>>` has the type `T`",
            ),
        ];
        for (body, needle) in cases {
            let reports = mono_reports(&format!("{DECLS}{body}"));
            assert!(
                reports.iter().any(|m| m.contains(needle)),
                "{needle}: {reports:#?}"
            );
            assert_eq!(reports.len(), 1, "{needle}: {reports:#?}");
        }
    }

    #[test]
    fn arc_generic_instance_checks_each_kind_that_lifts() {
        // Ground code reads an array or a closure member in its `Arc` form
        // also. `get` reads it at `T`.
        let src = r#"
            struct Bx<T> { v: T }
            fn get<T>(b: Arc<Bx<T>>) -> T { b.v }
            fn array(b: Arc<Bx<[i64; 2]>>) -> [i64; 2] { get(b) }
            fn closure(b: Arc<Bx<i64 -> i64>>) -> i64 { let f = get(b); f(1) }
            fn good(b: Arc<Bx<Arc<[i64; 2]>>>) -> Arc<[i64; 2]> { get(b) }
            struct Label { id: i64 }
            fn nullable(b: Arc<Bx<Nullable<Label>>>) -> Nullable<Label> { get(b) }
        "#;
        let reports = mono_reports(src);
        for instance in ["[i64; 2]", "i64 -> i64"] {
            let needle = format!(
                "the instantiation `get<{instance}>` grounds an `Arc` whose contents are not \
                 `Sync`: member `v` of `Arc<Bx<T>>` has the type `T`, which does not lift in \
                 generic code; here `T` is `{instance}`, and it is a plain `[shared]` rc box \
                 whose refcount is not atomic\n\
                 note: use `Arc<{instance}>` for `T`"
            );
            assert!(reports.iter().any(|m| m.contains(&needle)), "{reports:#?}");
        }
        // The box is below the `Nullable` that `T` is bound to.
        let nullable = "here `T` is `Nullable<Label>`, and `Label` below it is a plain \
                        `[shared]` rc box whose refcount is not atomic\n\
                        note: use `Nullable<Arc<Label>>` for `T`";
        assert!(reports.iter().any(|m| m.contains(nullable)), "{reports:#?}");
        assert_eq!(reports.len(), 3, "{reports:#?}");
    }

    #[test]
    fn arc_generic_instance_reads_an_array_element_as_written() {
        let src = r#"
            struct Label { id: i64 }
            fn first<T>(a: Arc<[T; 4]>) -> T { core::intrinsic::array::get(a, 0) }
            fn bad(a: Arc<[Label; 4]>) -> Label { first(a) }
            fn good(a: Arc<[Arc<Label>; 4]>) -> Arc<Label> { first(a) }
            fn scalar(a: Arc<[i64; 4]>) -> i64 { first(a) }
        "#;
        let reports = mono_reports(src);
        assert!(
            reports.iter().any(|m| m.contains(
                "the instantiation `first<Label>` grounds an `Arc` whose contents are not \
                 `Sync`: member `the array element` of `Arc<[T; 4]>` has the type `T`, which \
                 does not lift in generic code; here `T` is `Label`, and it is a plain \
                 `[shared]` rc box whose refcount is not atomic\n\
                 note: use `Arc<Label>` for `T`"
            )),
            "{reports:#?}"
        );
        assert_eq!(reports.len(), 1, "{reports:#?}");
    }

    #[test]
    fn arc_ground_code_lifts_the_member_of_a_generic_record() {
        // Ground code reads `Cons.0` of `Arc<List<Label>>` at `Arc<Label>`,
        // and a generic function accepts the list if `T` is `Arc<Label>`.
        let src = r#"
            struct Label { id: i64 }
            enum List<T> { Nil, Cons(T, List<T>) }
            fn head<T>(l: Arc<List<T>>, d: T) -> T {
                match l { List::Nil => d, List::Cons(h, _) => h }
            }
            fn ground(l: Arc<List<Label>>, d: Arc<Label>) -> Arc<Label> {
                match l { List::Nil => d, List::Cons(h, _) => h }
            }
            fn explicit(l: Arc<List<Arc<Label>>>, d: Arc<Label>) -> Arc<Label> { head(l, d) }
            fn pass<T>(l: Arc<T>) -> Arc<T> { l }
            fn opaque(l: Arc<List<Label>>) -> Arc<List<Label>> { pass(l) }
            // A record that declares an `Arc` member: ground code reads the
            // head in its `Arc` form, and generic code that does not read
            // through the member takes each instance.
            struct Holder<T> { l: Arc<List<T>> }
            fn held(h: Holder<Label>, d: Arc<Label>) -> Arc<Label> {
                match h.l { List::Nil => d, List::Cons(x, _) => x }
            }
            fn keep<T>(h: Holder<T>) -> Holder<T> { h }
            fn kept(h: Holder<Label>) -> Holder<Label> { keep(h) }
        "#;
        let reports = mono_reports(src);
        assert!(reports.is_empty(), "{reports:#?}");
    }

    #[test]
    fn arc_generic_instance_checks_only_the_arc_member_on_the_read_path() {
        let decls = "struct Label { id: i64 }
            struct Bx<T> { v: T }
            enum Opt<T> { No, Yes(T) }
            struct [value] Holder<T> { b: Arc<Bx<T>>, n: i64, o: Arc<Opt<T>> }
            enum Either<T> { Boxed(Arc<Bx<T>>), Pair((i64, i64)) }";
        // Each read stays off the `Arc` members, or goes through the
        // payload of a variant that has none.
        let accepted = [
            "fn read<T>(h: Holder<T>) -> i64 { h.n }
             fn test(h: Holder<Label>) -> i64 { read(h) }",
            "fn read<T>(h: Holder<T>) -> i64 { match h { Holder { n, .. } => n } }
             fn test(h: Holder<Label>) -> i64 { read(h) }",
            "fn read<T>(e: Either<T>) -> i64 {
                 match e { Either::Pair((x, _)) => x, _ => 0 }
             }
             fn test(e: Either<Label>) -> i64 { read(e) }",
        ];
        for body in accepted {
            let reports = mono_reports(&format!("{decls}\n{body}"));
            assert!(reports.is_empty(), "{body}: {reports:#?}");
        }
        // Each read goes through an `Arc` member to a member below it, or
        // reads the tag in its box.
        let rejected = [
            (
                "fn read<T>(h: Holder<T>) -> T { h.b.v }
                 fn test(h: Holder<Label>) -> Label { read(h) }",
                "member `v` of `Arc<Bx<T>>`",
            ),
            (
                "fn read<T>(h: Holder<T>) -> T { match h { Holder { b: Bx { v }, .. } => v } }
                 fn test(h: Holder<Label>) -> Label { read(h) }",
                "member `v` of `Arc<Bx<T>>`",
            ),
            (
                "fn read<T>(h: Holder<T>) -> i64 {
                     match h { Holder { o: Opt::Yes(_), .. } => 1, _ => 0 }
                 }
                 fn test(h: Holder<Label>) -> i64 { read(h) }",
                "member `Yes.0` of `Arc<Opt<T>>`",
            ),
            (
                "fn read<T>(e: Either<T>, d: T) -> T {
                     match e { Either::Boxed(Bx { v }) => v, _ => d }
                 }
                 fn test(e: Either<Label>, d: Label) -> Label { read(e, d) }",
                "member `v` of `Arc<Bx<T>>`",
            ),
        ];
        for (body, needle) in rejected {
            let reports = mono_reports(&format!("{decls}\n{body}"));
            assert!(
                reports.len() == 1 && reports[0].contains(needle),
                "{body}: {reports:#?}"
            );
        }
    }

    #[test]
    fn arc_behind_a_generic_member_is_checked_at_instantiation() {
        // A member-position `Arc` can ground without ever appearing in a
        // signature or expression type: `link: Nullable<Arc<T>>` is a legal
        // member (only a *direct* `Arc` slot is rejected at declaration) and
        // semi's wf check blocks on the generic — closing the record set
        // over fields is its only ground checkpoint, for both halves of the
        // check.
        let src = r#"
            struct Q { x: i64 }
            struct [value] V { q: Q }
            struct S { p: V }
            struct Holder<T> { link: Nullable<Arc<T>> }
            fn keep<T>(h: Holder<T>) -> Holder<T> { h }
            extern "C" trampoline "unsync_member" = keep<S>;
            extern "C" trampoline "non_box_member" = keep<i32>;
        "#;
        let reports = mono_reports(src);
        assert!(
            reports.iter().any(
                |m| m.contains("grounds an `Arc` whose contents are not `Sync`")
                    && m.contains("member `p.q`")
            ),
            "{reports:#?}"
        );
        assert!(
            reports
                .iter()
                .any(|m| m.contains("not a `[shared]` record, array, closure, or built-in integer")),
            "{reports:#?}"
        );
    }

    #[test]
    fn reports_polymorphic_recursion_through_a_record_member() {
        // Each `Deep` member needs one more instance of `Dbl`, so the closure
        // of the record set does not end.
        let src = r#"
            pub struct Pair<T> { a: T, b: T }
            pub enum Dbl<T> { Flat(T), Deep(Dbl<Pair<T>>) }
            pub fn hold(d: Dbl<i64>) -> i64 { 0 }
        "#;
        let reports = mono_reports(src);
        assert_eq!(reports.len(), 1, "{reports:#?}");
        assert!(
            reports[0].contains("recursion limit (128) while instantiating `Dbl`"),
            "{reports:#?}"
        );
    }

    #[test]
    fn recursion_limit_ends_the_inline_value_walk() {
        // `Wrap` stores each larger `Dbl` inline, so the infinite-size walk
        // has the same chain as the closure of the record set.
        let src = r#"
            pub struct [value] Wrap<T> { x: T }
            pub struct Pair<T> { a: T, b: T }
            pub enum [value] Dbl<T> { Flat(T), Deep(Wrap<Dbl<Pair<T>>>) }
            pub fn hold(d: Dbl<i64>) -> i64 { 0 }
        "#;
        let reports = mono_reports(src);
        assert_eq!(reports.len(), 1, "{reports:#?}");
        assert!(
            reports[0].contains("recursion limit (128) while instantiating `Wrap`"),
            "{reports:#?}"
        );
    }

    #[test]
    fn ground_value_recursion_is_rejected_at_instantiation() {
        // The def-level check cannot see a cycle closed through a generic:
        // `Wrap<T>` stores `T` inline, and instantiating it at a record that
        // contains `Wrap<A>` back closes the loop only once ground.
        let src = r#"
            struct [value] Wrap<T> { x: T }
            struct [value] A { w: Wrap<A> }
            fn f(a: A) -> i64 { 0 }
            extern "C" trampoline "f_ffi" = f;
        "#;
        let reports = mono_reports(src);
        assert!(
            reports
                .iter()
                .any(|m| m.contains("recursive `[value]` record of infinite size")),
            "{reports:#?}"
        );
    }

    #[test]
    fn ground_cell_element_bounds_are_rechecked() {
        // Semi defers a generic cell element; grounding is where the bounds
        // land: a bare shared record fails the lock kinds' Sync bound, a
        // record fails Atomic's primitive bound, while Sync instantiations
        // pass.
        let src = r#"
            struct Pair { a: i32 }
            fn hold<T>(m: Mutex<T>) -> Mutex<T> { m }
            fn count<T>(a: Atomic<T>) -> Atomic<T> { a }
            extern "C" trampoline "bad_mutex" = hold<Pair>;
            extern "C" trampoline "ok_mutex" = hold<i64>;
            extern "C" trampoline "bad_atomic" = count<Pair>;
            extern "C" trampoline "ok_atomic" = count<i64>;
        "#;
        let reports = mono_reports(src);
        assert!(
            reports
                .iter()
                .any(|m| m.contains("grounds a `Mutex` cell whose element is not `Sync`")),
            "{reports:#?}"
        );
        assert!(
            reports
                .iter()
                .any(|m| m.contains("grounds an `Atomic` cell whose element is")),
            "{reports:#?}"
        );
        assert_eq!(reports.len(), 2, "{reports:#?}");
    }

    #[test]
    fn ground_sync_bounds_are_rechecked() {
        // Semi solves a `Sync` goal that a generic blocks. Each kind of
        // binder must reject the instance that is not `Sync` and accept the
        // one that is. `(source, binder named in the report, report count)`.
        let prelude = r#"
            struct Plain { value: i64 }
            struct [value] Wrap<U> { u: U }
            fn need_sync<T: Sync>(x: T) -> T { x }
        "#;
        let cases = [
            // A function generic, behind a value record.
            (
                r#"
                fn relay<U>(x: Wrap<U>) -> Wrap<U> { need_sync(x) }
                fn bad(p: Plain) -> Plain { relay(Wrap<Plain>{u: p}).u }
                fn good(n: i64) -> i64 { relay(Wrap<i64>{u: n}).u }
                "#,
                "`need_sync` binds `T`",
                1,
            ),
            // A function generic, behind an associated type.
            (
                r#"
                trait Fam { type Out; fn make(self: Self) -> Self::Out; }
                impl Fam for i64 { type Out = Plain; fn make(self: Self) -> Plain { Plain { value: self } } }
                impl Fam for i32 { type Out = i32; fn make(self: Self) -> i32 { self } }
                fn relay<F: Fam>(f: F) -> F::Out { need_sync(f.make()) }
                fn bad(x: i64) -> Plain { relay(x) }
                fn good(x: i32) -> i32 { relay(x) }
                "#,
                "`need_sync` binds `T`",
                1,
            ),
            // A record parameter.
            (
                r#"
                struct [value] Guard<T: Sync> { v: T }
                fn mk<U>(u: U) -> Guard<Wrap<U>> { Guard<Wrap<U>> { v: Wrap<U>{ u: u } } }
                fn bad(p: Plain) -> Plain { mk(p).v.u }
                fn good(n: i64) -> i64 { mk(n).v.u }
                "#,
                "`Guard` binds `T`",
                1,
            ),
            // An impl generic.
            (
                r#"
                struct [value] Holder<T> { v: T }
                impl<T: Sync> Holder<T> { fn get(self: Self) -> T { self.v } }
                fn relay<U>(u: U) -> U { Holder<Wrap<U>>{ v: Wrap<U>{ u: u } }.get().u }
                fn bad(p: Plain) -> Plain { relay(p) }
                fn good(n: i64) -> i64 { relay(n) }
                "#,
                "get` binds `T`",
                1,
            ),
            // A generic of a trait method.
            (
                r#"
                trait Tr { fn m<T: Sync>(self: Self, x: T) -> T; }
                impl Tr for i64 { fn m<T: Sync>(self: Self, x: T) -> T { x } }
                fn relay<U>(u: U) -> U { let k: i64 = 1; k.m(Wrap<U>{ u: u }).u }
                fn bad(p: Plain) -> Plain { relay(p) }
                fn good(n: i64) -> i64 { relay(n) }
                "#,
                "m` binds `T`",
                1,
            ),
            // A bound that has `Sync` as a supertrait. The instance of `g`
            // and the instance of `need_sync` in its body both report.
            (
                r#"
                trait Shareable: Sync { }
                impl<U> Shareable for Wrap<U> { }
                fn g<T: Shareable>(x: T) -> T { need_sync(x) }
                fn bad(p: Plain) -> Plain { g(Wrap<Plain>{ u: p }).u }
                fn good(n: i64) -> i64 { g(Wrap<i64>{ u: n }).u }
                "#,
                "`g` binds `T`",
                2,
            ),
        ];
        for (body, binder, count) in cases {
            let reports = mono_reports(&format!("{prelude}{body}"));
            assert!(
                reports.iter().any(|m| m.contains(binder)),
                "{body}: {reports:#?}"
            );
            assert!(
                reports
                    .iter()
                    .all(|m| m.contains("to a type that is not `Sync`")),
                "{body}: {reports:#?}"
            );
            assert_eq!(reports.len(), count, "{body}: {reports:#?}");
        }
    }

    #[test]
    fn ground_arc_closure_captures_are_rechecked() {
        // Semi defers a capture type that a generic blocks. The instance
        // that grounds it to a plain box reports; the `Sync` one does not.
        let src = r#"
            struct Plain { value: i64 }
            fn hold<T>(t: T) -> Arc<() -> T> { || t }
            fn bad(p: Plain) -> i64 { hold(p); 0 }
            fn good(n: i64) -> i64 { hold(n); 0 }
        "#;
        let reports = mono_reports(src);
        assert!(
            reports
                .iter()
                .any(|m| m.contains("grounds an `Arc` closure whose capture is not `Sync`")),
            "{reports:#?}"
        );
        assert_eq!(reports.len(), 1, "{reports:#?}");
    }

    #[test]
    fn generic_arc_array_element_defers_to_mono() {
        // `Arc<T>` as an array element defers in semi and checks on each
        // ground instance, including types with no array intrinsic call.
        let src = r#"
            import core::intrinsic::array;
            pub struct Leaf { v: i64 }
            pub struct Wrap<T> { arr: [T; 2] }
            fn mk<T>(x: Arc<T>) -> Arc<[Arc<T>; 2]> {
                array::splat<Arc<[Arc<T>; 2]>>(x)
            }
            pub fn good() -> i64 {
                let a = mk(Arc<Leaf> { v: 7 });
                array::get(a, 0).v
            }
            pub fn bad(w: Wrap<Arc<[i64; 2]>>) -> i64 { 0 }
        "#;
        let reports = mono_reports(src);
        assert!(
            reports
                .iter()
                .any(|m| m.contains("grounds an array element type that is not supported")),
            "{reports:#?}"
        );
        assert_eq!(reports.len(), 1, "{reports:#?}");
    }

    #[test]
    fn inferred_arc_closure_call_and_match_arms_elaborate() {
        let src = r#"
            fn id<T>(x: T) -> T { x }
            pub fn call_through_hole() -> i64 {
                let f: Arc<(i64) -> i64> = |x| x + 1;
                let g = id(f);
                g(41)
            }
            pub fn match_arms(b: bool) -> Arc<(i64) -> i64> {
                match b {
                    true => |x| x + 1,
                    false => |x| x + 2
                }
            }
        "#;
        let reports = mono_reports(src);
        assert!(reports.is_empty(), "{reports:#?}");
    }

    #[test]
    fn arc_generic_accepts_shared_box_instantiations() {
        // A `[shared]` record, an array, and a closure are all shared rc
        // boxes, so grounding `Arc<T>` at them is fine.
        let src = r#"
            struct Data { value: i64 }
            fn passthrough<T>(a: Arc<T>) -> Arc<T> { a }
            extern "C" trampoline "ok_record" = passthrough<Data>;
            extern "C" trampoline "ok_array" = passthrough<[f64; 8]>;
            extern "C" trampoline "ok_closure" = passthrough<(i64) -> i64>;
        "#;
        let reports = mono_reports(src);
        assert!(reports.is_empty(), "{reports:#?}");
    }

    #[test]
    fn field_link_generic_accepts_regional() {
        // `Wrapper<T>` with `[field] T` instantiated at a regional record is fine.
        let src = r#"
            struct [regional] TestCell<T> { v: T, next: [field] TestCell<T> }
            struct [regional] Wrapper<T> { inner: [field] T }
            regional fn use_ok(w: [flex] Wrapper<TestCell<i32>>) -> i32 { 0 }
        "#;
        with_full(src, |full| {
            let syms = symbols(full);
            assert!(syms.iter().any(|s| s.contains("use_ok")), "{syms:?}");
        });
    }

    #[test]
    fn field_link_generic_must_be_regional() {
        // `struct [regional] Wrapper<T> { inner: [field] T }` requires `T` to be
        // regional. Instantiating `Wrapper` at a value record is rejected at the
        // call boundary, even with no function-body assignment.
        let src = r#"
            struct Pair { a: i32 }
            struct [regional] Wrapper<T> { inner: [field] T }
            regional fn use_bad(w: [flex] Wrapper<Pair>) -> i32 { 0 }
        "#;
        with_tcx(|tcx| {
            let interner = std::sync::Arc::new(reussir_syntax::new_threaded_interner());
            let parse = reussir_syntax::parse_with_interner(src, interner.clone());
            assert!(parse.ok(), "parse errors: {:#?}", parse.errors);
            let prog = surface::program(&parse.root);
            let elab = elaborate(tcx, &prog, &interner);
            assert!(
                !elab.has_errors(),
                "elaboration errors: {:#?}",
                elab.reports
            );
            let (_full, reports) = monomorphize(&elab.mono_input());
            assert!(
                reports.iter().any(|r| r.message.contains("`[field]` link")),
                "expected a `[field]` regionality diagnostic, got {reports:#?}"
            );
        });
    }

    // ----- cross-package monomorphization -----

    /// Elaborate `dep_src` as package `dep`, reduce it to its export closure,
    /// print the interface, re-parse, and declare it into a consumer
    /// elaborating `app_src` as package `app` — the round trip `--extern`
    /// performs — then monomorphize the consumer. `edit` mutates the printed
    /// interface text in between (identity for the well-formed cases). The text
    /// and the binary form of the interface must give the same program.
    fn mono_with_dep(
        dep_src: &str,
        app_src: &str,
        edit: impl Fn(String) -> String,
        f: impl for<'a, 'tcx> Fn(&Elaborator<'a, 'tcx>, &mir::Program<'tcx>, &[Report]),
    ) {
        let printed = [false, true].map(|is_binary| {
            let mut printed = String::new();
            mono_with_interface(dep_src, app_src, &edit, is_binary, |elab, full, reports| {
                f(elab, full, reports);
                printed =
                    crate::full::mir::print::Printer::new(&elab.defs, elab.resolver).program(full);
            });
            printed
        });
        assert_eq!(printed[0], printed[1]);
    }

    fn mono_with_interface(
        dep_src: &str,
        app_src: &str,
        edit: impl Fn(String) -> String,
        is_binary: bool,
        f: impl for<'a, 'tcx> FnOnce(&Elaborator<'a, 'tcx>, &mir::Program<'tcx>, &[Report]),
    ) {
        use std::sync::Arc;

        use reussir_syntax::Interner as _;
        use reussir_syntax::source::FileId;

        use crate::full::interface::{RRI_FORMAT, export_closure};
        use crate::semi::externs::ExternPackage;
        use crate::semi::hir::interface::{self, Loaded};
        use crate::semi::hir::print::{InterfaceEmit, Printer as HirPrinter};
        use crate::semi::{PackageFile, elaborate_package};

        with_tcx(|tcx| {
            let dep_interner = Arc::new(reussir_syntax::new_threaded_interner());
            let mut dep_keys = dep_interner.clone();
            let dep = dep_keys.get_or_intern("dep");
            let parse = reussir_syntax::parse_with_interner(dep_src, dep_interner.clone());
            assert!(parse.ok(), "dep parse errors: {:#?}", parse.errors);
            let prog = surface::program(&parse.root);
            let files = [PackageFile {
                file: FileId::ROOT,
                module: vec![dep],
                program: &prog,
            }];
            let dep_elab = elaborate_package(tcx, &files, &dep_interner);
            assert!(
                !dep_elab.has_errors(),
                "dep elab errors: {:#?}",
                dep_elab.reports
            );
            let closure = export_closure(&dep_elab.mono_input());
            let strings: Vec<_> = dep_elab
                .strings
                .entries()
                .into_iter()
                .filter(|(token, _)| closure.strings.contains(token))
                .collect();
            let text = HirPrinter::new(&dep_elab.defs, dep_elab.resolver)
                .with_interface(InterfaceEmit {
                    format: RRI_FORMAT,
                    package: "dep",
                    producer: "t",
                    bodies: &closure.bodies,
                    protos: &closure.protos,
                    records: &closure.records,
                    requirements: &dep_elab.feature_requirements,
                    file_root: None,
                })
                .program(&dep_elab.elaborated, &strings, &dep_elab.records, &[]);
            let text = edit(text);
            let file;
            let interface = if is_binary {
                let raw = crate::semi::hir::build::parse_raw(&text).expect("interface re-parses");
                file = interface::write(&raw).expect("the tables are complete");
                Loaded::from_binary(None, &file)
            } else {
                Loaded::from_text(&text)
            };
            let interface = interface.expect("interface loads");

            let interner = Arc::new(reussir_syntax::new_threaded_interner());
            let mut keys = interner.clone();
            let app = keys.get_or_intern("app");
            let parse = reussir_syntax::parse_with_interner(app_src, interner.clone());
            assert!(parse.ok(), "app parse errors: {:#?}", parse.errors);
            let prog = surface::program(&parse.root);
            let files = [PackageFile {
                file: FileId::ROOT,
                module: vec![app],
                program: &prog,
            }];
            let mut elab = Elaborator::new(tcx, &interner);
            elab.declare_extern_packages(&[ExternPackage {
                name: "dep",
                interface: &interface,
                files: &[],
            }]);
            elab.run_package(&files);
            assert!(!elab.has_errors(), "app elab errors: {:#?}", elab.reports);
            let (full, reports) = monomorphize(&elab.mono_input());
            f(&elab, &full, &reports);
        });
    }

    /// The printed text of one function item (`fn @sym… {…}` / `fn @sym…;`)
    /// out of a whole-program MIR dump.
    fn mir_item(program_text: &str, symbol: &str) -> String {
        let needle = format!("fn @{symbol}(");
        program_text
            .split("\n\n")
            .find(|item| item.contains(&needle))
            .unwrap_or_else(|| panic!("`{symbol}` not in:\n{program_text}"))
            .to_owned()
    }

    /// An imported generic instantiates in the consumer byte-for-byte like
    /// the same instantiation made inside the dependency: same `_RI` symbol
    /// (path-based v0 mangling), same lowered body, callee resolved to the
    /// dependency's ground helper — which itself lowers to a bodyless
    /// declaration (its definition lives in the dep's artifact).
    #[test]
    fn imported_generic_instantiates_like_the_dep_itself() {
        use crate::full::mir::print::Printer as MirPrinter;

        const DEP: &str = "fn helper(x: i64) -> i64 { x + 1 }\n\
                           pub fn twice<T : Num>(x: T) -> T { helper(0); x + x }";

        // The dependency's own instantiation of `twice<i64>`.
        let dep_side = with_tcx(|tcx| {
            use std::sync::Arc;

            use reussir_syntax::Interner as _;
            use reussir_syntax::source::FileId;

            use crate::semi::{PackageFile, elaborate_package};

            let interner = Arc::new(reussir_syntax::new_threaded_interner());
            let mut keys = interner.clone();
            let dep = keys.get_or_intern("dep");
            let src = format!("{DEP}\npub fn local_use(n: i64) -> i64 {{ twice(n) }}");
            let parse = reussir_syntax::parse_with_interner(&src, interner.clone());
            assert!(parse.ok(), "{:#?}", parse.errors);
            let prog = surface::program(&parse.root);
            let files = [PackageFile {
                file: FileId::ROOT,
                module: vec![dep],
                program: &prog,
            }];
            let elab = elaborate_package(tcx, &files, &interner);
            assert!(!elab.has_errors(), "{:#?}", elab.reports);
            let (full, reports) = monomorphize(&elab.mono_input());
            assert!(reports.is_empty(), "{reports:#?}");
            let text = MirPrinter::new(&elab.defs, elab.resolver).program(&full);
            mir_item(&text, "_RINvC3dep5twicexE")
        });

        mono_with_dep(
            DEP,
            "pub fn use_it(n: i64) -> i64 { dep::twice(n) }",
            |text| text,
            |elab, full, reports| {
                assert!(reports.is_empty(), "{reports:#?}");
                let text = MirPrinter::new(&elab.defs, elab.resolver).program(full);
                let instance = mir_item(&text, "_RINvC3dep5twicexE");
                assert_eq!(
                    instance, dep_side,
                    "the consumer's instance must match the dep's own"
                );
                assert!(
                    instance.contains('{'),
                    "the instance is a definition:\n{instance}"
                );
                // The private ground callee crossed as a prototype only.
                let helper = mir_item(&text, "_RNvC3dep6helper");
                assert!(helper.trim_end().ends_with(';'), "a declaration:\n{helper}");
                // The consumer's own root calls the instance by symbol.
                let user = mir_item(&text, "_RNvC3app6use_it");
                assert!(user.contains("_RINvC3dep5twicexE"), "{user}");
            },
        );
    }

    /// An imported ground `pub` function lowers to a declaration when called
    /// and is not emitted at all otherwise: imported functions are never mono
    /// roots (the dependency compiled their bodies; a consumer root would
    /// re-emit a definition it does not have).
    #[test]
    fn imported_grounds_declare_when_called_and_never_root() {
        mono_with_dep(
            "pub fn ground(x: i64) -> i64 { x + 1 }\n\
             pub fn unused(x: i64) -> i64 { x + 2 }",
            "pub fn go(n: i64) -> i64 { dep::ground(n) }",
            |text| text,
            |_, full, reports| {
                assert!(reports.is_empty(), "{reports:#?}");
                let called = full
                    .functions
                    .iter()
                    .find(|f| full.symbol(f.symbol) == "_RNvC3dep6ground")
                    .expect("called import declared");
                assert!(called.body.is_none(), "declaration, not definition");
                assert!(
                    !symbols(full).iter().any(|s| s.contains("unused")),
                    "uncalled imports must not seed: {:?}",
                    symbols(full)
                );
            },
        );
    }

    /// An imported `#[inline]` function has its body in the consumer; the
    /// private function that it calls stays a declaration.
    #[test]
    fn imported_inline_functions_keep_the_body() {
        mono_with_dep(
            "fn step(x: i64) -> i64 { x + 1 }\n\
             #[inline] pub fn next(x: i64) -> i64 { step(x) }\n\
             #[inline(substitution)] pub fn last(x: i64) -> i64 { next(x) }\n\
             #[inline] pub fn unused(x: i64) -> i64 { x }",
            "#[inline] pub fn go(x: i64) -> i64 { dep::last(x) }",
            |text| text,
            |_, full, reports| {
                assert!(reports.is_empty(), "{reports:#?}");
                let mut found: Vec<_> = full
                    .functions
                    .iter()
                    .map(|f| (full.symbol(f.symbol), f.inline, f.body.is_some()))
                    .collect();
                found.sort_by_key(|(symbol, ..)| *symbol);
                assert_eq!(
                    found,
                    [
                        ("_RNvC3app2go", Some(InlineMode::Normal), true),
                        ("_RNvC3dep4last", Some(InlineMode::Substitution), true),
                        ("_RNvC3dep4next", Some(InlineMode::Normal), true),
                        ("_RNvC3dep4step", None, false),
                    ]
                );
            },
        );
    }

    /// Imported items never join the consumer's export surface: the closure
    /// seeds from the consumer's own items only. An imported private function
    /// with a body is `mono_exported`, because its package can define the same
    /// symbol; a declaration and a `pub` function are not.
    #[test]
    fn imported_functions_never_seed_exports() {
        mono_with_dep(
            "fn helper(x: i64) -> i64 { x }\n\
             fn inner<T : Num>(x: T) -> T { x }\n\
             pub fn api<T : Num>(x: T) -> T { helper(0); inner(x) }",
            "fn local_helper(x: i64) -> i64 { x }\n\
             pub fn wrap<T : Num>(x: T) -> T { local_helper(0); dep::api(x) }",
            |text| text,
            |elab, full, reports| {
                assert!(reports.is_empty(), "{reports:#?}");
                let closure = crate::full::interface::export_closure(&elab.mono_input());
                for def in closure.bodies.iter().chain(&closure.protos) {
                    let path = elab.defs.path(*def).display(elab.resolver);
                    assert!(
                        path.starts_with("app::"),
                        "a consumer does not re-export its dependency: {path}"
                    );
                }
                for f in &full.functions {
                    let symbol = full.symbol(f.symbol);
                    if symbol.contains("dep") {
                        assert_eq!(f.mono_exported, symbol.contains("inner"), "{symbol}");
                    }
                }
                // The consumer's own reachable private ground still exports.
                let local = full
                    .functions
                    .iter()
                    .find(|f| full.symbol(f.symbol) == "_RNvC3app12local_helper")
                    .expect("local helper emitted");
                assert!(local.mono_exported);
            },
        );
    }

    /// Strings referenced by imported bodies merge into the program table by
    /// their content-addressed token — shared literals collapse to one entry.
    #[test]
    fn extern_strings_merge_by_token() {
        mono_with_dep(
            "pub fn tagged<T : Num>(x: T) -> i64 {
                 let s = (\"from-dep\", \"a\", \"b\", \"c\", \"d\"); 0
             }",
            "pub fn go(n: i64) -> i64 {
                 let t = (\"from-dep\", \"e\", \"f\", \"g\", \"h\"); dep::tagged(n)
             }",
            |text| text,
            |_, full, reports| {
                assert!(reports.is_empty(), "{reports:#?}");
                let hits = full
                    .string_literals
                    .iter()
                    .filter(|(_, payload)| payload == "from-dep")
                    .count();
                assert_eq!(hits, 1, "{:?}", full.string_literals);
                assert_eq!(full.string_literals.len(), 9);
                assert!(
                    full.string_literals
                        .is_sorted_by_key(|(token, _)| token.words()),
                    "{:?}",
                    full.string_literals
                );
            },
        );
    }

    /// A record reachable only through an imported body still resolves a
    /// ground layout (the `note_records` path reads the shared record table,
    /// which holds imported records).
    #[test]
    fn records_used_only_by_imported_bodies_get_layouts() {
        mono_with_dep(
            "struct Hidden { v: i64 }\n\
             pub fn boxed<T : Num>(x: T) -> i64 { let h = Hidden { v: 1 }; h.v }",
            "pub fn go(n: i64) -> i64 { dep::boxed(n) }",
            |text| text,
            |_, full, reports| {
                assert!(reports.is_empty(), "{reports:#?}");
                let hidden = full
                    .records
                    .iter()
                    .find(|r| full.symbol(r.symbol) == "_RNvC3dep6Hidden")
                    .expect("imported record instance collected");
                let mir::RecordLayout::Compound(_, members) = hidden.layout else {
                    panic!("compound layout expected, got {:?}", hidden.layout);
                };
                assert_eq!(members.len(), 1, "fields resolved, not defaulted");
            },
        );
    }

    /// An instantiation target that is neither local nor imported is a
    /// reported error, not a silent skip: with externs in play the skip would
    /// manufacture an undefined symbol at link time. Simulated by stripping a
    /// shipped generic out of the interface (a stale/incomplete `.rri`).
    #[test]
    fn unknown_instantiation_target_reports() {
        // The text form reports this when it loads.
        mono_with_interface(
            "fn helper<T>(x: T) -> T { x }\n\
             pub fn api<T>(x: T) -> T { helper(x) }",
            "pub fn go(n: i64) -> i64 { dep::api(n) }",
            |text| {
                // Drop the `helper` item wholesale (items are separated by
                // blank lines), leaving `api`'s shipped body calling a def
                // the interface no longer carries.
                text.split("\n\n")
                    .filter(|item| !item.starts_with("fn #dep::helper"))
                    .collect::<Vec<_>>()
                    .join("\n\n")
            },
            true,
            |_, _, reports| {
                assert!(
                    reports.iter().any(|r| {
                        r.message.contains(
                            "cannot read `dep::api` from the interface of its package: \
                             cannot find `dep::helper`",
                        )
                    }),
                    "{reports:#?}"
                );
            },
        );
    }

    #[test]
    fn generic_assigned_into_link_must_be_regional() {
        // Assigning a `Nullable<T>` into a flex link records that `T` must be
        // regional (a body-discovered requirement, not just `[flex] T` params).
        // Instantiating at a non-regional type is rejected at the call boundary.
        let src = r#"
            struct Pair { a: i32 }
            struct [regional] Box<T> { item: [field] T }
            regional fn store<T>(b: [flex] Box<T>, z: Nullable<T>) -> i32 { b->item := z; 0 }
            regional fn use_bad(b: [flex] Box<Pair>, z: Nullable<Pair>) -> i32 { store(b, z) }
        "#;
        with_tcx(|tcx| {
            let interner = std::sync::Arc::new(reussir_syntax::new_threaded_interner());
            let parse = reussir_syntax::parse_with_interner(src, interner.clone());
            assert!(parse.ok(), "parse errors: {:#?}", parse.errors);
            let prog = surface::program(&parse.root);
            let elab = elaborate(tcx, &prog, &interner);
            assert!(
                !elab.has_errors(),
                "elaboration errors: {:#?}",
                elab.reports
            );
            let (_full, reports) = monomorphize(&elab.mono_input());
            assert!(
                reports
                    .iter()
                    .any(|r| r.message.contains("regional record")),
                "expected a regionality diagnostic, got {reports:#?}"
            );
        });
    }
}
