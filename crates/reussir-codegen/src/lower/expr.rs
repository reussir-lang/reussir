//! Function and expression lowering: the per-function recursive tree-walk that
//! emits MLIR ops for each Full MIR expression.
//!
//! # SSA environment
//!
//! The variable environment ([`Env`]) maps each [`VarId`] to the melior [`Value`]
//! that holds it, and carries the enclosing region handle. melior values borrow
//! the block they were built in, so an `scf.if` branch or a `region-run` body —
//! which builds into its own block — is a nested scope. Because variable ids are
//! globally unique, such a scope only ever appends bindings, so rather than
//! copying the environment it is entered through [`Env::subscope`], which lends
//! it reborrowed at the inner block's shorter lifetime and rewinds the additions
//! (and any region swap) on return.

use std::cell::RefCell;
use std::rc::Rc;

use indexmap::{IndexMap, IndexSet};
use rapidhash::RapidHashMap;
use rustc_hash::{FxBuildHasher, FxHashMap};

use reussir_backend::builders;
use reussir_backend::dialect;
use reussir_backend::dialect::ty::{ReussirCapability, ReussirLifeScope};
use reussir_backend::melior::Context;
use reussir_backend::melior::dialect::arith::{self, CmpfPredicate, CmpiPredicate};
use reussir_backend::melior::dialect::{func, memref, scf};
use reussir_backend::melior::ir::attribute::{
    ArrayAttribute, Attribute, DenseI64ArrayAttribute, FlatSymbolRefAttribute, IntegerAttribute,
    StringAttribute, TypeAttribute,
};
use reussir_backend::melior::ir::operation::{OperationBuilder, OperationMutLike};
use reussir_backend::melior::ir::r#type::{FunctionType, IntegerType, MemRefType};
use reussir_backend::melior::ir::{
    Block, BlockLike, Identifier, Location, Operation, Region, RegionLike, Type, Value, ValueLike,
};
use reussir_backend::rcgmp;

use reussir_core::full::mir::{self, DecisionTree, Expr, ExprKind, SwitchCases};
use reussir_core::full::ownership::{
    OwnershipTable, RcOp, RecordTable, analyze_function, subtrees,
};
use reussir_core::intrinsic::{ArrayFn, CellFn, IntrinsicOp};
use reussir_core::literal::{self, Integer};
use reussir_core::semi::const_eval::{ConstScalar, ConstValue, is_const_scalar_ty};
use reussir_core::semi::hir::{ArithOp, CmpOp, ExprId, InlineMode, VarId};
use reussir_core::semi::ty::{Flexivity, IntTy, Ty, TyCtxt, TyKind};
use reussir_core::surface::{Span, Visibility};
use reussir_core::utils::string::StringToken;
use reussir_syntax::kind::{Resolver, TokenKey};
use smallvec::SmallVec;

use crate::source::{FileId, SourceCache};

use super::debug::DebugScope;
use super::ty::{TypeCtx, field_link_element, is_unit, num_class, regional_capability};
use super::{LinkagePolicy, LoweringError, Result, err};

mod bigint;

/// The lexical environment threaded through one block scope: the SSA value bound
/// to each in-scope variable, together with the enclosing region handle regional
/// allocations flow into.
///
/// The region is genuinely environmental — it is inherited unchanged across an
/// `if` branch and swapped for the body's own arena handle inside a `region-run`
/// — so it rides here rather than as a separate threaded argument. It is `None`
/// outside any region: a `regional` function seeds it with its implicit region
/// parameter, and a plain function leaves it unset.
///
/// A nested block (an `if` branch, a `region-run` body, a `match` arm) is a
/// nested scope that only ever *appends* to its append-only tables — variable
/// ids are globally unique, so a scope never rebinds one already in `vars`, and
/// `temps`/`anchors` are searched most-recent-first so an inner entry shadows an
/// outer one at the same key. That lets a subscope be recovered by truncating
/// each table back to its length on entry (see [`Env::subscope`]) instead of
/// copying, which is why `vars` is an insertion-ordered map.
///
/// The last two tables serve `match` lowering, which walks a compiled
/// [`DecisionTree`](reussir_core::full::mir::DecisionTree) rather than plain
/// arms:
///
/// * `temps` maps a temporary expression's [`ExprId`] to the SSA value it
///   produced. `vars` names *variables* for the reference-count ops, but a
///   decision tree may match on an anonymous temporary (`match tail(xs) { … }`),
///   whose per-leaf drop the ownership pass keys to the scrutinee's own id — this
///   is the id→value lookup that lets that drop name the value. `temp_tys` on the
///   [`Lowerer`] holds the matching type (it outlives the block, so it cannot
///   ride here).
/// * `anchors` records the value or reference reached at each scrutinee
///   [`Path`](reussir_core::full::mir::Path) as the decision tree descends, so a
///   leaf binding or a nested `Switch` projects the rest of its path from the
///   nearest already-materialized point. A dispatch arm pushes the narrowed case
///   reference at the switch's path, shadowing the enclosing entry there.
struct Env<'c, 'b, 'tcx> {
    vars: IndexMap<VarId, Value<'c, 'b>, rustc_hash::FxBuildHasher>,
    region: Option<Value<'c, 'b>>,
    /// Function execution context, preserved through nested control-flow scopes.
    is_kernel: bool,
    temps: IndexMap<ExprId, Value<'c, 'b>, rustc_hash::FxBuildHasher>,
    anchors: Vec<(SmallVec<[u32; 4]>, Anchor<'c, 'b, 'tcx>)>,
    /// The arms of `Nat`/`Int` matches the walk is inside (see
    /// [`bigint_switch`](Lowerer::bigint_switch)).
    int_arms: Vec<bigint::IntArm<'c, 'b>>,
    /// The root anchors whose scrutinee the ownership analysis gave to the
    /// root switch of their match.
    moved_roots: Vec<usize>,
    /// Guard bindings of values a `Nat`/`Int` match produced that the guard
    /// itself does not read: the success leaf binds them, taking the arm's
    /// value, so the guard never computes them.
    deferred: Vec<(usize, VarId, &'tcx [u32])>,
}

/// A point already materialized while walking a `match`
/// [`DecisionTree`](reussir_core::full::mir::DecisionTree), keyed in
/// [`Env::anchors`] by the [`Path`](reussir_core::full::mir::Path) it sits at.
#[derive(Clone, Copy)]
enum Anchor<'c, 'b, 'tcx> {
    /// The match root: the loaded scrutinee value (an `rc` pointer for a boxed
    /// enum, the inline aggregate for a `[value]` one).
    Root { val: Value<'c, 'b>, ty: Ty<'tcx> },
    /// The non-null arm of a nullable switch: the unwrapped pointer, which has
    /// the path of the nullable itself. `whole` is the nullable and its type,
    /// for a binding that names it.
    NonNull {
        val: Value<'c, 'b>,
        ty: Ty<'tcx>,
        whole: (Value<'c, 'b>, Ty<'tcx>),
    },
    /// A dispatch arm's narrowed reference to a variant's case payload. The case
    /// payload compound has no MIR [`Ty`], so its fields are projected through
    /// the variant's own field-type list rather than the record layout.
    ///
    /// `whole` is the *un-narrowed* enum value that was dispatched at this path —
    /// the [`Cursor`] `resolve` produced before the borrow. A binding (or nested
    /// switch) that names the whole switched value resolves to this path with an
    /// empty suffix, and gets `whole` back rather than a projection into the case
    /// payload (which has no field for "the value itself").
    Case {
        reference: Value<'c, 'b>,
        variant: &'tcx mir::VariantDef<'tcx>,
        cap: ReussirCapability,
        /// The case reference's atomic kind, inherited from the dispatched
        /// enum's box (whole-subtree rule) — arm-field projections derive
        /// their link discipline from it.
        atomic: bool,
        whole: Cursor<'c, 'b, 'tcx>,
    },
}

impl<'c, 'b, 'tcx> Env<'c, 'b, 'tcx> {
    /// An empty environment carrying `region` as its enclosing region handle.
    fn new(region: Option<Value<'c, 'b>>, is_kernel: bool) -> Self {
        Self {
            vars: IndexMap::default(),
            region,
            is_kernel,
            temps: IndexMap::default(),
            anchors: Vec::new(),
            int_arms: Vec::new(),
            moved_roots: Vec::new(),
            deferred: Vec::new(),
        }
    }

    /// The nullable, with its type, that a switch of the match at `root_idx`
    /// unwrapped at `path`.
    fn unwrapped_nullable(
        &self,
        root_idx: usize,
        path: &[u32],
    ) -> Option<(Value<'c, 'b>, Ty<'tcx>)> {
        self.anchors[root_idx..]
            .iter()
            .find_map(|(at, anchor)| match anchor {
                Anchor::NonNull { whole, .. } if at[..] == *path => Some(*whole),
                _ => None,
            })
    }

    /// Run `f` in a nested block scope: it borrows the environment reborrowed at
    /// the nested block's (shorter) lifetime `'s`, and everything it adds is
    /// discarded afterwards — `vars`/`temps`/`anchors` are truncated back to their
    /// lengths on entry and `region` is restored (a `region-run` body swaps in its
    /// own handle for the duration).
    ///
    /// The nested block's SSA values are shorter-lived than this environment
    /// (they borrow a block the caller created for the scope), and `&mut` is
    /// invariant, so the borrow checker will not let `f` insert them through a
    /// `&mut Env<'c, 'b, 'tcx>`. This performs the one reborrow that shortens the
    /// value lifetime; it is sound because every binding `f` makes at `'s` is
    /// removed before returning, so no `'s`-lived value is ever observed at `'b`.
    fn subscope<'s, R>(&mut self, f: impl FnOnce(&mut Env<'c, 's, 'tcx>) -> R) -> R
    where
        'b: 's,
    {
        let vars_mark = self.vars.len();
        let temps_mark = self.temps.len();
        let anchors_mark = self.anchors.len();
        // A branch may settle an arm value its sibling still owns: restore them.
        let saved_arms = self.int_arms.clone();
        let saved_moved = self.moved_roots.clone();
        let deferred_mark = self.deferred.len();
        let saved_region = self.region;
        let saved_kernel = self.is_kernel;
        // SAFETY: `'b: 's`, so viewing the stored `Value<'c, 'b>`s as
        // `Value<'c, 's>` is a lifetime *shortening* — a sound covariant coercion
        // the compiler declines to perform through the invariant `&mut`. `short`
        // aliases `*self`, but `self` is untouched until `f` returns, and the
        // truncate/restore below removes every `'s`-lived value `f` added before
        // `self` is next read at `'b`.
        let short: &mut Env<'c, 's, 'tcx> =
            unsafe { &mut *(self as *mut Env<'c, 'b, 'tcx>).cast() };
        let r = f(short);
        self.vars.truncate(vars_mark);
        self.temps.truncate(temps_mark);
        self.anchors.truncate(anchors_mark);
        self.int_arms = saved_arms;
        self.moved_roots = saved_moved;
        self.deferred.truncate(deferred_mark);
        self.region = saved_region;
        self.is_kernel = saved_kernel;
        r
    }
}

/// The state threaded through a field-projection walk: either a loaded value or a
/// borrowed reference into a record, each tagged with its ground MIR type so the
/// next step can consult the record layout and pick the right op.
#[derive(Clone, Copy)]
enum Cursor<'c, 'b, 'tcx> {
    /// A loaded SSA value of record or scalar type `ty`. For a `[value]` record
    /// this is the inline aggregate; for a `[shared]`/`[regional]` record it is
    /// the `rc` pointer.
    Value { val: Value<'c, 'b>, ty: Ty<'tcx> },
    /// A borrowed `!reussir.ref<…, cap>` into a record whose MIR type is `ty`.
    /// `cap` is the reference's capability, carried so a further projection out
    /// of it picks the matching projected-reference capability. `atomic` is
    /// the reference's atomic kind: the whole-subtree rule — interior
    /// references of an atomically counted box stay in the atomic context,
    /// and member links derive their refcount discipline from it.
    Ref {
        val: Value<'c, 'b>,
        ty: Ty<'tcx>,
        cap: ReussirCapability,
        atomic: bool,
    },
}

/// How a single field projects out of a record reference: the field's MIR type,
/// the projected reference's element type and capability, and whether the
/// projection is a pointer link to load (an `rc` member) rather than an inline
/// sub-field to keep navigating by reference. See
/// [`projected_member`](Lowerer::projected_member). `atomic` carries the
/// parent reference's atomic context into the projected reference.
struct ProjectedMember<'c, 'tcx> {
    field_ty: Ty<'tcx>,
    elem_ty: Type<'c>,
    proj_cap: ReussirCapability,
    is_link: bool,
    atomic: bool,
}

/// Per-program lowering state: the context to build in, the type arena, the
/// program whose symbol table resolves callee/trampoline names, the [`TypeCtx`]
/// that lowers types and resolves record layouts, and the record table the
/// ownership analysis consults. Reused across functions.
///
/// Two side-tables hold state for the function currently being lowered (reset on
/// entry to [`function`](Self::function)): the [`OwnershipTable`] that says where
/// to emit reference-count ops, and the type of each named local (so a `dup`/
/// `drop` keyed by a variable knows whether to emit an `rc` op or to recurse
/// through an inline record).
/// A `reussir.const_seq.global` to emit: its symbol, its sequence type for
/// an array payload (a dense payload implies it), and the payload.
pub(super) struct ConstSeqGlobal<'c> {
    pub symbol: String,
    pub seq_type: Option<Type<'c>>,
    pub payload: Attribute<'c>,
}

pub(super) struct Lowerer<'c, 'p, 'tcx> {
    pub(super) context: &'c Context,
    pub(super) tcx: &'p TyCtxt<'tcx>,
    pub(super) program: &'p mir::Program<'tcx>,
    pub(super) tys: TypeCtx<'c, 'p, 'tcx>,
    records: RecordTable<'tcx>,
    functions: super::FunctionTable<'p, 'tcx>,
    /// The `#[inline]` functions that this module refers to, in the order of
    /// their first use. The module defines each of them (see
    /// [`super::LinkagePolicy`]).
    inline_uses: RefCell<IndexSet<mir::Symbol, FxBuildHasher>>,
    /// Resolves MIR byte spans to file/line/column; `None` lowers to `unknown`
    /// locations.
    pub(super) source: Option<&'p SourceCache>,
    /// Resolves interned source names for debug info; `Some` (with `source`)
    /// enables DWARF variable/type emission. See [`debug`](super::debug).
    pub(super) names: Option<&'p dyn Resolver<TokenKey>>,
    ownership: RefCell<Rc<OwnershipTable>>,
    /// The tables of the functions that replaced a call.
    substituted_ownership: RefCell<FxHashMap<mir::Symbol, Rc<OwnershipTable>>>,
    var_tys: RefCell<FxHashMap<VarId, Ty<'tcx>>>,
    /// Ground types of the temporary expressions currently held in
    /// [`Env::temps`], so a reference-count op the ownership pass keyed to such a
    /// temporary (a `match` scrutinee's per-arm drop) can pick the right op.
    temp_tys: RefCell<FxHashMap<ExprId, Ty<'tcx>>>,
    /// The location attached to ops as they are built. Set to the current
    /// expression's span by [`expr`](Self::expr) (saved and restored around each
    /// node), so every op a node emits shares that node's source position.
    cur_loc: RefCell<Location<'c>>,
    /// The file the current function's spans index (functions from different
    /// files share one module); set by [`function`](Self::function).
    pub(super) cur_file: std::cell::Cell<FileId>,
    cur_symbol: std::cell::Cell<Option<mir::Symbol>>,
    /// The function that [`location`](Self::location) puts each position in.
    pub(super) scope: std::cell::Cell<DebugScope<'c>>,
    /// Keep each call as a call. Source coverage counts the lines of a function
    /// in the function itself.
    keep_calls: bool,
    substitutions: RefCell<super::Substitutions>,
    /// Whether a `region.run` encloses the current block, also from outside a
    /// closure body.
    in_region_run: std::cell::Cell<bool>,
    /// The codegen unit being emitted; functions outside it lower to
    /// declarations (see [`super::CodegenUnit`]).
    unit: super::CodegenUnit,
    /// The debug types built so far (see [`debug`](super::debug)).
    pub(super) dbg_types: super::debug::DebugTypeCache<'c, 'tcx>,
    /// String-literal payloads by token, for `str.select` pattern emission.
    string_payloads: RapidHashMap<StringToken, &'p str>,
    /// How definitions map to LLVM linkage (see [`LinkagePolicy`]).
    linkage: LinkagePolicy,
    /// Sanitizer function-attribute strings (e.g. `sanitize_address`) each
    /// emitted function definition carries via the `passthrough` attribute —
    /// LLVM's sanitizer passes only instrument plain memory accesses in
    /// functions attributed for them (see [`super::Sanitizer`]).
    sanitize_attrs: Vec<&'static str>,
}

impl<'c, 'p, 'tcx> Lowerer<'c, 'p, 'tcx> {
    pub(super) fn new(
        context: &'c Context,
        tcx: &'p TyCtxt<'tcx>,
        program: &'p mir::Program<'tcx>,
        source: Option<&'p SourceCache>,
        names: Option<&'p dyn Resolver<TokenKey>>,
        linkage: LinkagePolicy,
    ) -> Self {
        Lowerer {
            context,
            tcx,
            program,
            tys: TypeCtx::new(context, tcx, program),
            records: RecordTable::from_records(&program.records),
            functions: super::function_table(program),
            inline_uses: RefCell::default(),
            source,
            names,
            ownership: RefCell::default(),
            substituted_ownership: RefCell::default(),
            var_tys: RefCell::new(FxHashMap::default()),
            temp_tys: RefCell::new(FxHashMap::default()),
            cur_loc: RefCell::new(Location::unknown(context)),
            cur_file: std::cell::Cell::new(FileId::ROOT),
            cur_symbol: std::cell::Cell::new(None),
            scope: std::cell::Cell::default(),
            keep_calls: false,
            substitutions: RefCell::default(),
            in_region_run: std::cell::Cell::new(false),
            unit: super::CodegenUnit { index: 0, count: 1 },
            dbg_types: super::debug::DebugTypeCache::new(),
            string_payloads: program
                .string_literals
                .iter()
                .map(|(token, payload)| (*token, payload.as_str()))
                .collect(),
            linkage,
            sanitize_attrs: Vec::new(),
        }
    }

    /// Restrict this lowerer to one codegen unit of a partitioned build.
    pub(super) fn with_unit(mut self, unit: super::CodegenUnit) -> Self {
        self.unit = unit;
        self
    }

    /// Whether each module that uses `func` defines it, instead of the home
    /// unit only. The JIT resolves a symbol across modules, so it does not
    /// copy a function.
    pub(super) fn defined_by_use(&self, func: &mir::Function<'tcx>) -> bool {
        func.inline.is_some()
            && func.body.is_some()
            && !func.is_kernel
            && self.linkage
                == LinkagePolicy::Aot {
                    dedup_instances: true,
                }
    }

    /// Whether no other object can define `func` or refer to it. All its calls
    /// are then in this module, so a pass can change the body for them. A
    /// later JIT module can refer to each definition, so none is local there.
    fn is_local(&self, func: &mir::Function<'tcx>) -> bool {
        matches!(self.linkage, LinkagePolicy::Aot { .. })
            && func.visibility == Visibility::Private
            && !func.mono_exported
            && !self.unit.is_split()
    }

    /// Record that the module refers to the function `symbol`.
    pub(super) fn use_function(&self, symbol: mir::Symbol) {
        if let Some(func) = self.functions.get(&symbol)
            && self.defined_by_use(func)
        {
            self.inline_uses.borrow_mut().insert(symbol);
        }
    }

    /// The function of the use `index`, counted from the first one. A
    /// definition can add more uses.
    pub(super) fn inline_use(&self, index: usize) -> Option<&'p mir::Function<'tcx>> {
        let symbol = *self.inline_uses.borrow().get_index(index)?;
        self.functions.get(&symbol).copied()
    }

    /// Set the sanitizer attribute strings each emitted definition carries.
    pub(super) fn with_sanitize_attrs(mut self, attrs: Vec<&'static str>) -> Self {
        self.sanitize_attrs = attrs;
        self
    }

    /// Prepare the module for source coverage (see
    /// [`keep_calls`](Self::keep_calls)).
    pub(super) fn with_source_coverage(mut self, source_coverage: bool) -> Self {
        self.keep_calls = source_coverage;
        self
    }

    /// Whether debug info should be emitted (both a source map and a name
    /// resolver were supplied).
    pub(super) fn debug_enabled(&self) -> bool {
        self.source.is_some() && self.names.is_some()
    }

    /// The location currently attached to emitted ops (see [`cur_loc`](Self::cur_loc)).
    pub(super) fn loc(&self) -> Location<'c> {
        *self.cur_loc.borrow()
    }

    /// The location of a MIR span of the current function, in its
    /// [`scope`](Self::scope).
    pub(super) fn location(&self, span: Option<Span>) -> Location<'c> {
        self.scope
            .get()
            .locate(self.context, self.position(self.cur_file.get(), span))
    }

    /// Resolve a MIR span (an offset into `file`) to a `FileLineColRange`, or
    /// `unknown` without a source cache or span — or when the file's content
    /// could not be obtained (a re-ingested dump whose source is virtual or
    /// missing), since offsets then resolve to nothing.
    pub(super) fn position(&self, file: FileId, span: Option<Span>) -> Location<'c> {
        match (self.source, span) {
            (Some(cache), Some(span)) if cache.is_available(file) => {
                let (start_line, start_col) = cache.line_col(file, span.start as usize);
                let (end_line, end_col) = cache.line_col(file, span.end as usize);
                Location::file_line_col_range(
                    self.context,
                    cache.name(file),
                    start_line,
                    start_col,
                    end_line,
                    end_col,
                )
            }
            _ => Location::unknown(self.context),
        }
    }

    /// Record the ground type of a local, so reference-count ops keyed by it can
    /// pick the right instruction.
    fn bind_var_ty(&self, var: VarId, ty: Ty<'tcx>) {
        self.var_tys.borrow_mut().insert(var, ty);
    }

    fn var_ty(&self, var: VarId) -> Option<Ty<'tcx>> {
        self.var_tys.borrow().get(&var).copied()
    }

    fn temp_ty(&self, id: ExprId) -> Option<Ty<'tcx>> {
        self.temp_tys.borrow().get(&id).copied()
    }

    /// Lower one MIR function to a `func.func` operation.
    pub(super) fn function(&self, func: &mir::Function<'tcx>) -> Result<Operation<'c>> {
        // The function's spans index its own declaration file; every
        // `location` below resolves against it.
        self.cur_file.set(func.file);
        self.cur_symbol.set(Some(func.symbol));
        self.scope.set(self.function_scope(func));
        self.substitutions.borrow_mut().define(func.symbol);
        if func.is_kernel {
            return Err(LoweringError::at_source(
                "a kernel function must use kernel SSA lowering",
                func.file,
                func.body.and_then(|b| b.span),
            ));
        }
        // The entry-level ops (block args, return) take the body's source
        // position; nested nodes refine it as they are walked.
        let loc = self.location(func.body.and_then(|b| b.span));
        self.cur_loc.replace(loc);
        // A `regional` function takes the region it allocates into as an implicit
        // leading `!reussir.region` parameter. Unit parameters retain their
        // source positions in MIR but have no physical SSA argument.
        let user_param_tys = func
            .params
            .iter()
            .filter(|p| !is_unit(p.ty))
            .map(|p| self.tys.mlir_ty(p.ty))
            .collect::<Result<Vec<_>>>()?;
        let mut param_tys = Vec::with_capacity(user_param_tys.len() + 1);
        if func.is_regional {
            param_tys.push(self.tys.region_type());
        }
        param_tys.extend_from_slice(&user_param_tys);
        let ret = func.return_ty;
        let result_tys = if is_unit(ret) {
            Vec::new()
        } else {
            vec![self.tys.mlir_ty(ret)?]
        };
        let fn_ty = FunctionType::new(self.context, &param_tys, &result_tys);

        // A partitioned build emits the body only in the function's home
        // unit; everywhere else the symbol is a declaration the linker
        // resolves across objects. An `#[inline]` function has no home unit.
        let symbol = self.program.symbol(func.symbol);
        let emit_body = self.defined_by_use(func) || self.unit.is_home(symbol);

        // Reset the per-function side-tables, then run the ownership analysis for
        // this body so the tree-walk can emit each node's reference-count ops.
        self.ownership
            .replace(Rc::new(analyze_function(self.tcx, func, &self.records)));
        self.var_tys.borrow_mut().clear();
        self.temp_tys.borrow_mut().clear();

        let region = Region::new();
        if let Some(body) = func.body.filter(|_| emit_body) {
            let block_args: SmallVec<[(Type<'c>, Location<'c>); 8]> =
                param_tys.iter().map(|t| (*t, loc)).collect();
            let block = Block::new(&block_args);
            // The implicit region parameter (regional functions only) leads the
            // block arguments and is not a source variable; it seeds the
            // environment's region rather than being bound as a local. Source
            // parameters follow it.
            let (region_handle, param_base) = if func.is_regional {
                let arg = block
                    .argument(0)
                    .map_err(|e| LoweringError(format!("missing region argument: {e}").into()))?;
                (Some(arg.into()), 1)
            } else {
                (None, 0)
            };
            let mut env = Env::new(region_handle, func.is_kernel);
            for (i, p) in func.params.iter().filter(|p| !is_unit(p.ty)).enumerate() {
                let arg = block
                    .argument(param_base + i)
                    .map_err(|e| LoweringError(format!("missing block argument: {e}").into()))?;
                env.vars.insert(p.var, arg.into());
                self.bind_var_ty(p.var, p.ty);
            }
            let value = self.expr(&block, &mut env, body)?;
            if is_unit(ret) {
                block.append_operation(func::r#return(&[], loc));
            } else {
                let v =
                    value.ok_or_else(|| LoweringError("non-unit body produced no value".into()))?;
                block.append_operation(func::r#return(&[v], loc));
            }
            region.append_block(block);
        }

        // A `private` function carries an explicit `sym_visibility` attribute;
        // the printer renders it as the `private` keyword. Only a local
        // function has it: `sccp` changes the body of a private function for
        // the arguments of the calls in this module, but the linker can keep a
        // mergeable definition for the calls of other objects
        // (*agentic-note*: design-rri-inline-functions). A body-less
        // declaration must be `private` (an MLIR `func.func` rule; its LLVM
        // linkage is external either way, which is what cross-unit resolution
        // needs).
        let mut attributes = vec![(
            Identifier::new(self.context, "reussir.coverage_origin"),
            StringAttribute::new(self.context, symbol).into(),
        )];
        if func.transform_anchor && emit_body {
            attributes.push((
                Identifier::new(self.context, "reussir.transform_anchor"),
                Attribute::unit(self.context),
            ));
            attributes.push((
                Identifier::new(self.context, "no_inline"),
                Attribute::unit(self.context),
            ));
        }
        if !emit_body || func.body.is_none() || self.is_local(func) {
            attributes.push((
                Identifier::new(self.context, "sym_visibility"),
                StringAttribute::new(self.context, "private").into(),
            ));
        }
        if func.body.is_some_and(super::launch::contains_launch) {
            attributes.push((
                Identifier::new(self.context, "ifrt.function"),
                Attribute::unit(self.context),
            ));
        }
        // Sanitizer attributes ride the `llvm.passthrough` attribute
        // FuncToLLVM folds into the `llvm.func`'s inherent `passthrough`;
        // LLVM's sanitizer passes only instrument plain memory accesses in
        // functions carrying them. A declaration needs none — its home unit
        // annotates the body.
        let inline_hint = func
            .inline
            .filter(|&mode| mode == InlineMode::Normal)
            .map(|_| "inlinehint");
        if emit_body
            && func.body.is_some()
            && (inline_hint.is_some() || !self.sanitize_attrs.is_empty())
        {
            let strings: Vec<Attribute> = inline_hint
                .into_iter()
                .chain(self.sanitize_attrs.iter().map(|a| a.as_ref()))
                .map(|a| StringAttribute::new(self.context, a).into())
                .collect();
            attributes.push((
                Identifier::new(self.context, "llvm.passthrough"),
                ArrayAttribute::new(self.context, &strings).into(),
            ));
        }
        // A call of a cold function changes few registers of the caller. The
        // convention must be the same in each module, so a declaration also
        // has the attributes. `reussir-convert-to-llvm` ignores the convention
        // on targets that do not support it (*agentic-note*: design-X0SA).
        if func.cold {
            attributes.push((
                Identifier::new(self.context, "llvm.cold"),
                Attribute::unit(self.context),
            ));
            attributes.push((
                Identifier::new(self.context, "llvm.CConv"),
                Attribute::parse(self.context, "#llvm.cconv<preserve_mostcc>")
                    .expect("valid calling convention"),
            ));
        }
        // The function's LLVM linkage (an `llvm.linkage` attribute FuncToLLVM
        // carries onto the `llvm.func`). Declarations stay plain external.
        if let Some(linkage) = self.llvm_linkage(func) {
            let attr = format!("#llvm.linkage<{linkage}>");
            attributes.push((
                Identifier::new(self.context, "llvm.linkage"),
                Attribute::parse(self.context, &attr)
                    .unwrap_or_else(|| panic!("malformed linkage attribute {attr}")),
            ));
        }
        // Debug info (when enabled): the parameters' names/types as an attribute
        // the conversion pass reads, and the function's own location fused with a
        // subprogram attribute. A body-less declaration gets neither — its home
        // unit describes it (a declaration must not carry a DISubprogram
        // definition).
        let func_loc = if emit_body && func.body.is_some() {
            if let Some(args) = self.dbg_func_args_attr(func) {
                attributes.push(args);
            }
            self.subprogram_location(func)
        } else {
            // A body-less function is a declaration wherever it lowers — an
            // extern prototype has no home unit at all — and a declaration
            // must not carry a DISubprogram definition.
            self.location(func.body.and_then(|b| b.span))
        };

        Ok(func::func(
            self.context,
            StringAttribute::new(self.context, symbol),
            TypeAttribute::new(fn_ty.into()),
            region,
            &attributes,
            func_loc,
        ))
    }

    /// Build one Reussir-side FFI rc-glue pair: `acquire` increments and
    /// `release` decrements the box of a value of `glue.ty`. Bound by the
    /// generated foreign wrappers' `Clone`/`Drop` impls, so the symbols must
    /// stay external for the linked bitcode to resolve them.
    pub(super) fn ffi_rc_glue_pair(
        &self,
        glue: &mir::FfiRcGlue<'tcx>,
        define: bool,
    ) -> Result<[Operation<'c>; 2]> {
        let loc = Location::unknown(self.context);
        let ty = self.tys.mlir_ty(glue.ty)?;
        let attributes = if define {
            self.ffi_glue_attributes()
        } else {
            SmallVec::from_buf([(
                Identifier::new(self.context, "sym_visibility"),
                StringAttribute::new(self.context, "private").into(),
            )])
        };
        let build = |symbol: &str, inc: bool| -> Result<Operation<'c>> {
            let mut attributes = attributes.clone();
            if !inc {
                attributes.push((
                    Identifier::new(self.context, "reussir.foreign_drop"),
                    Attribute::unit(self.context),
                ));
            }
            let region = Region::new();
            if define {
                let block = Block::new(&[(ty, loc)]);
                let arg = block
                    .argument(0)
                    .map_err(|e| LoweringError(format!("missing glue argument: {e}").into()))?
                    .into();
                let op = if inc {
                    dialect::rc_inc(self.context, arg, loc).into()
                } else {
                    self.build_rc_dec(arg, glue.ty, loc)
                };
                block.append_operation(op);
                block.append_operation(func::r#return(&[], loc));
                region.append_block(block);
            }
            Ok(func::func(
                self.context,
                StringAttribute::new(self.context, symbol),
                TypeAttribute::new(FunctionType::new(self.context, &[ty], &[]).into()),
                region,
                &attributes,
                loc,
            ))
        };
        Ok([
            build(self.program.symbol(glue.acquire), true)?,
            build(self.program.symbol(glue.release), false)?,
        ])
    }

    /// Build one borrowed comparison entry. The foreign caller retains both
    /// operands; two increments turn them into the owned arguments consumed by
    /// the ordinary semantic adapter. No decrement belongs here: ownership in
    /// the target settles those acquired values.
    pub(super) fn ffi_trait_glue(&self, glue: &mir::FfiTraitGlue<'tcx>) -> Result<Operation<'c>> {
        let loc = Location::unknown(self.context);
        let ty = self.tys.mlir_ty(glue.ty)?;
        let ret = self.tys.mlir_ty(glue.ret)?;
        let block = Block::new(&[(ty, loc), (ty, loc)]);
        let lhs: Value<'c, '_> = block
            .argument(0)
            .map_err(|e| LoweringError(format!("missing trait-glue argument: {e}").into()))?
            .into();
        let rhs: Value<'c, '_> = block
            .argument(1)
            .map_err(|e| LoweringError(format!("missing trait-glue argument: {e}").into()))?
            .into();
        block.append_operation(dialect::rc_inc(self.context, lhs, loc).into());
        block.append_operation(dialect::rc_inc(self.context, rhs, loc).into());
        let target = FlatSymbolRefAttribute::new(self.context, self.program.symbol(glue.target));
        let call =
            block.append_operation(func::call(self.context, target, &[lhs, rhs], &[ret], loc));
        let result = call
            .result(0)
            .map_err(|e| LoweringError(format!("missing trait-glue result: {e}").into()))?
            .into();
        block.append_operation(func::r#return(&[result], loc));
        let region = Region::new();
        region.append_block(block);

        let attributes = self.ffi_glue_attributes();
        Ok(func::func(
            self.context,
            StringAttribute::new(self.context, self.program.symbol(glue.entry)),
            TypeAttribute::new(FunctionType::new(self.context, &[ty, ty], &[ret]).into()),
            region,
            &attributes,
            loc,
        ))
    }

    /// Ground FFI glue can be emitted independently by multiple downstream
    /// packages. AOT links coalesce identical definitions; JIT keeps ordinary
    /// external linkage, matching the generic-instance policy.
    fn ffi_glue_attributes(&self) -> SmallVec<[(Identifier<'c>, Attribute<'c>); 1]> {
        if matches!(
            self.linkage,
            LinkagePolicy::Aot {
                dedup_instances: true
            }
        ) {
            SmallVec::from_buf([(
                Identifier::new(self.context, "llvm.linkage"),
                Attribute::parse(self.context, "#llvm.linkage<weak_odr>")
                    .expect("valid weak_odr linkage attribute"),
            )])
        } else {
            SmallVec::new()
        }
    }

    /// Declare an opaque instance's drop hook: `func.func private
    /// @hook(!reussir.rc<!reussir.ffi_object<…>>)`. The `rc.dec` lowering
    /// calls it; the definition arrives with the linked foreign bitcode.
    pub(super) fn ffi_drop_hook_decl(
        &self,
        record: &mir::RecordInstance<'tcx>,
        drop_hook: mir::Symbol,
    ) -> Result<Operation<'c>> {
        let loc = Location::unknown(self.context);
        let ty = self.tys.mlir_ty(record.ty)?;
        Ok(func::func(
            self.context,
            StringAttribute::new(self.context, self.program.symbol(drop_hook)),
            TypeAttribute::new(FunctionType::new(self.context, &[ty], &[]).into()),
            Region::new(),
            &[(
                Identifier::new(self.context, "sym_visibility"),
                StringAttribute::new(self.context, "private").into(),
            )],
            loc,
        ))
    }

    /// The LLVM linkage for a lowered function under the session's
    /// [`LinkagePolicy`], or `None` to leave the (external) default.
    ///
    /// A monomorphized generic instance is recognized by its v0 symbol: mono
    /// mangles an instantiated item as `path-with-args` (`"I" path {type}+
    /// "E"`), so exactly the instantiated symbols start with `_RI`. That makes
    /// the classification stable across the textual-MIR round trip without
    /// widening the MIR itself.
    fn llvm_linkage(&self, func: &mir::Function<'tcx>) -> Option<&'static str> {
        let symbol = self.program.symbol(func.symbol);
        let defined_by_use = self.defined_by_use(func);
        // Declarations — body-less functions, and every function outside its
        // home codegen unit — stay plain external for cross-object resolution.
        if func.body.is_none() || !(defined_by_use || self.unit.is_home(symbol)) {
            return None;
        }
        let LinkagePolicy::Aot { dedup_instances } = self.linkage else {
            return None;
        };
        if self.is_local(func) {
            return Some("internal");
        }
        if defined_by_use {
            return Some("linkonce_odr");
        }
        // Another compilation unit may instantiate the same generic, or emit
        // the same trait glue — emit the definition as mergeable. This holds
        // for a private generic too: a pub generic caller can force its
        // instantiation from downstream packages.
        let is_instance = symbol.starts_with("_RI")
            || self
                .program
                .ffi_trait_glue
                .iter()
                .any(|glue| glue.target == func.symbol);
        if !is_instance || !dedup_instances {
            return None;
        }
        // The home unit of a partitioned build may hold no reference of its
        // own to the instance (only sibling units do), and a `linkonce_odr`
        // definition with no local use is fair game for GlobalDCE. With one
        // unit, each object that calls a private instance defines it.
        if func.visibility == Visibility::Private && !self.unit.is_split() {
            Some("linkonce_odr")
        } else {
            Some("weak_odr")
        }
    }

    /// Lower an expression into `block`, returning the SSA value holding its
    /// result (`None` for a unit-typed expression).
    ///
    /// Around the node's own ops, this emits the reference-count ops the
    /// ownership analysis placed at its anchor: the `before` ops first, then the
    /// node, then the `after` ops (which may reference the node's freshly-produced
    /// value, e.g. to increment a borrowed field or drop a discarded result).
    ///
    /// The enclosing region a regional construction or `regional` call allocates
    /// into travels in `env` (see [`Env`]), so it need not be threaded here.
    fn expr<'b>(
        &self,
        block: &'b Block<'c>,
        env: &mut Env<'c, 'b, 'tcx>,
        e: &Expr<'tcx>,
    ) -> Result<Option<Value<'c, 'b>>> {
        // Attach this node's source position to every op it emits, restoring the
        // enclosing node's position afterwards.
        let prev = self.cur_loc.replace(self.location(e.span));
        let result = (|| {
            self.emit_rc_before(block, env, e.id)?;
            let value = self.expr_inner(block, env, e)?;
            self.emit_rc_after(block, env, e.id, e.ty, value)?;
            Ok(value)
        })();
        self.cur_loc.replace(prev);
        result
    }

    /// Lower the node itself, without its surrounding reference-count ops.
    fn expr_inner<'b>(
        &self,
        block: &'b Block<'c>,
        env: &mut Env<'c, 'b, 'tcx>,
        e: &Expr<'tcx>,
    ) -> Result<Option<Value<'c, 'b>>> {
        use ExprKind::*;
        if env.is_kernel && !matches!(e.kind, Var(_) | Seq(_) | Let { .. } | If(..)) {
            return Err(LoweringError::at_source(
                "a kernel operation cannot use host lowering",
                self.cur_file.get(),
                e.span,
            ));
        }
        let loc = self.loc();
        match &e.kind {
            Tuple(fields) => self.tuple(block, env, e.ty, fields).map(Some),
            While {
                state,
                initial,
                condition,
                body,
            } => self.lower_while(block, env, *state, initial, condition, body),
            // Emitted at full width via the textual APInt path — the value
            // was range-checked against `e.ty` at monomorphization.
            ConstInt(n) if e.ty.bigint().is_some() => {
                Ok(Some(self.bigint_constant(block, n, e.ty)?))
            }
            ConstInt(n) => Ok(Some(self.wide_int_constant(block, n, e.ty)?)),
            ConstBool(b) => {
                let i1 = IntegerType::new(self.context, 1).into();
                let attr = IntegerAttribute::new(i1, i64::from(*b)).into();
                Ok(Some(
                    self.append(block, arith::constant(self.context, attr, loc)),
                ))
            }
            ConstChar(c) => {
                let i32_ty = IntegerType::new(self.context, 32).into();
                let attr = IntegerAttribute::new(i32_ty, i64::from(*c)).into();
                Ok(Some(
                    self.append(block, arith::constant(self.context, attr, loc)),
                ))
            }
            // The single decimal→binary rounding in the pipeline: the exact
            // literal is rounded into the target format host-side (no Rust
            // float involved, so bf16/f16 work like f32/f64) and the bits are
            // emitted through MLIR's hexadecimal form, which is exact.
            ConstFloat(f) => {
                let fp = match *e.ty.kind() {
                    TyKind::Fp(fp) => fp,
                    _ => return err("float literal with a non-float type"),
                };
                let (exp_bits, mant_bits) = literal::ieee_params(fp).ok_or_else(|| {
                    LoweringError(format!("`{fp:?}` has no settled encoding").into())
                })?;
                let bits = f.to_ieee_bits(exp_bits, mant_bits).map_err(|_| {
                    // Unreachable after the mono range check; keep it an error.
                    LoweringError(format!("float literal `{f}` overflows its type").into())
                })?;
                let mlir_ty = self.tys.mlir_ty(e.ty)?;
                let digits = ((1 + exp_bits + mant_bits) as usize).div_ceil(4);
                let text = format!("0x{bits:0digits$X} : {mlir_ty}");
                let attr = Attribute::parse(self.context, &text).ok_or_else(|| {
                    LoweringError(format!("could not build float constant `{text}`").into())
                })?;
                Ok(Some(
                    self.append(block, arith::constant(self.context, attr, loc)),
                ))
            }
            Var(v) => {
                // A unit-typed variable has no SSA value (e.g. `let x = (); x`),
                // so it is never stored in `env`; lower it to `None` rather than
                // reporting it as unbound.
                if is_unit(e.ty) {
                    Ok(None)
                } else {
                    env.vars
                        .get(v)
                        .copied()
                        .map(Some)
                        .ok_or_else(|| LoweringError(format!("unbound variable {v:?}").into()))
                }
            }
            Negate(x) => self.negate(block, env, x).map(Some),
            Not(x) => self.not(block, env, x).map(Some),
            Arith(l, op, r) => self.arith(block, env, l, *op, r, e.ty).map(Some),
            // A `core::intrinsic::<family>` call: dispatch to the family's op
            // builder over the (scalar) operands. Each family owns its own
            // dialect ops and attributes; the backend pipeline's dialect
            // conversions take the emitted op from there.
            Intrinsic { op, args } => match op {
                IntrinsicOp::Object { func } => {
                    use reussir_core::intrinsic::ObjectFn;
                    let [arg] = args else {
                        return err("object intrinsic expects one argument");
                    };
                    let value = self
                        .expr(block, env, arg)?
                        .ok_or_else(|| LoweringError("object operand produced no value".into()))?;
                    self.remember_temp(env, arg, value);
                    if !self.tys.is_managed_rc(arg.ty) {
                        return err("object intrinsic requires an RC-managed object");
                    }
                    match func {
                        ObjectFn::IsUnique => Ok(Some(
                            self.append(
                                block,
                                dialect::rc_is_unique(
                                    self.context,
                                    IntegerType::new(self.context, 1).into(),
                                    value,
                                    loc,
                                )
                                .into(),
                            ),
                        )),
                        ObjectFn::UnsafeInc | ObjectFn::UnsafeDec => {
                            let mut operation: Operation<'c> = if *func == ObjectFn::UnsafeInc {
                                dialect::rc_inc(self.context, value, loc).into()
                            } else {
                                self.build_rc_dec(value, arg.ty, loc)
                            };
                            operation.set_attribute("unsafe", Attribute::unit(self.context));
                            block.append_operation(operation);
                            Ok(None)
                        }
                    }
                }
                IntrinsicOp::Panic => {
                    debug_assert!(args.is_empty(), "panic has no value operands");
                    block.append_operation(
                        dialect::panic(
                            self.context,
                            StringAttribute::new(self.context, "explicit panic"),
                            loc,
                        )
                        .into(),
                    );
                    self.poison_value(block, e.ty)
                }
                IntrinsicOp::Math { func, flag } => {
                    let mut operands = Vec::with_capacity(args.len());
                    for a in args.iter() {
                        let v = self.expr(block, env, a)?.ok_or_else(|| {
                            LoweringError("intrinsic operand produced no value".into())
                        })?;
                        operands.push(v);
                    }
                    let result = self.tys.mlir_ty(e.ty)?;
                    let fastmath =
                        reussir_core::intrinsic::FastMath(*flag)
                            .mlir_attr()
                            .map(|text| {
                                Attribute::parse(self.context, &text)
                                    .expect("valid fastmath attribute")
                            });
                    let built = super::math::math_operation(
                        self.context,
                        *func,
                        &operands,
                        result,
                        fastmath,
                        loc,
                    );
                    Ok(Some(self.append(block, built)))
                }
                IntrinsicOp::Pjrt { func } => self.lower_pjrt_intrinsic(block, env, e, *func, args),
                IntrinsicOp::BigInt { func } => self
                    .lower_bigint_intrinsic(block, env, e, *func, args)
                    .map(Some),
                IntrinsicOp::Cell { func } => self.lower_cell_intrinsic(block, env, e, *func, args),
                IntrinsicOp::Simd { func } => self.lower_simd_intrinsic(block, env, e, *func, args),
                IntrinsicOp::Ptr {
                    func,
                    access,
                    arith,
                } => {
                    use reussir_core::intrinsic::{PtrArithFlag, PtrFn};
                    let mut operands = Vec::with_capacity(args.len());
                    for a in args.iter() {
                        let v = self.expr(block, env, a)?.ok_or_else(|| {
                            LoweringError("pointer operand produced no value".into())
                        })?;
                        operands.push(v);
                    }
                    let access = builders::PtrAccess {
                        volatile: access.volatile,
                        nontemporal: access.nontemporal,
                        invariant: access.invariant,
                        invariant_group: access.invariant_group,
                        align: access.align,
                    };
                    let built = match func {
                        PtrFn::Offset => {
                            let flags = match arith {
                                PtrArithFlag::None => builders::PtrAddFlags::None,
                                PtrArithFlag::Nusw => builders::PtrAddFlags::Nusw,
                                PtrArithFlag::Nuw => builders::PtrAddFlags::Nuw,
                                PtrArithFlag::Inbounds => builders::PtrAddFlags::Inbounds,
                            };
                            builders::ptr_add(operands[0], operands[1], flags, loc)
                        }
                        PtrFn::Mask => builders::ptr_mask(operands[0], operands[1], loc),
                        PtrFn::Addr => {
                            builders::ptr_addr(operands[0], self.tys.mlir_ty(e.ty)?, loc)
                        }
                        PtrFn::ExposeAddr => {
                            builders::ptr_expose_addr(operands[0], self.tys.mlir_ty(e.ty)?, loc)
                        }
                        // The address moves; the provenance stays that of the
                        // pointer.
                        PtrFn::WithProvenance => {
                            let address = operands[1].r#type();
                            let from =
                                self.append(block, builders::ptr_addr(operands[0], address, loc));
                            let delta = self.append(block, arith::subi(operands[1], from, loc));
                            builders::ptr_add(operands[0], delta, builders::PtrAddFlags::None, loc)
                        }
                        // `Ptr` and `ConstPtr` are one MLIR type.
                        PtrFn::AsConst | PtrFn::AsMut => return Ok(Some(operands[0])),
                        PtrFn::LaunderInvariantGroup => {
                            builders::ptr_launder_invariant_group(operands[0], loc)
                        }
                        PtrFn::StripInvariantGroup => {
                            builders::ptr_strip_invariant_group(operands[0], loc)
                        }
                        PtrFn::FromAddr => {
                            builders::ptr_from_addr(operands[0], self.tys.mlir_ty(e.ty)?, loc)
                        }
                        PtrFn::Diff => builders::ptr_diff(
                            operands[0],
                            operands[1],
                            self.tys.mlir_ty(e.ty)?,
                            loc,
                        ),
                        // A vector is read at the alignment of one lane, and a
                        // mask as a byte per lane.
                        PtrFn::Load if matches!(e.ty.kind(), TyKind::Simd { .. }) => {
                            let (memory, align, mask) = self.simd_memory(e.ty)?;
                            let access = builders::PtrAccess {
                                align: if access.align == 0 {
                                    align
                                } else {
                                    access.align
                                },
                                ..access
                            };
                            let loaded = builders::ptr_load(operands[0], memory, access, loc);
                            if !mask {
                                loaded
                            } else {
                                let bytes = self.append(block, loaded);
                                let zero = self.simd_bytes_zero(block, memory);
                                arith::cmpi(self.context, CmpiPredicate::Ne, bytes, zero, loc)
                            }
                        }
                        PtrFn::Store if matches!(args[1].ty.kind(), TyKind::Simd { .. }) => {
                            let (memory, align, mask) = self.simd_memory(args[1].ty)?;
                            let access = builders::PtrAccess {
                                align: if access.align == 0 {
                                    align
                                } else {
                                    access.align
                                },
                                ..access
                            };
                            let value = match mask {
                                true => self.append(block, arith::extui(operands[1], memory, loc)),
                                false => operands[1],
                            };
                            block.append_operation(builders::ptr_store(
                                value,
                                operands[0],
                                access,
                                loc,
                            ));
                            return Ok(None);
                        }
                        // A `bool` occupies a byte in memory, where it is 0 or 1.
                        PtrFn::Load if matches!(e.ty.kind(), TyKind::Bool) => {
                            let byte = self.append(
                                block,
                                builders::ptr_load(
                                    operands[0],
                                    IntegerType::new(self.context, 8).into(),
                                    access,
                                    loc,
                                ),
                            );
                            arith::trunci(byte, self.tys.mlir_ty(e.ty)?, loc)
                        }
                        PtrFn::Load => {
                            builders::ptr_load(operands[0], self.tys.mlir_ty(e.ty)?, access, loc)
                        }
                        PtrFn::Store => {
                            let value = if matches!(args[1].ty.kind(), TyKind::Bool) {
                                let byte = IntegerType::new(self.context, 8).into();
                                self.append(block, arith::extui(operands[1], byte, loc))
                            } else {
                                operands[1]
                            };
                            block.append_operation(builders::ptr_store(
                                value,
                                operands[0],
                                access,
                                loc,
                            ));
                            return Ok(None);
                        }
                        PtrFn::TypeOffset
                        | PtrFn::Advance
                        | PtrFn::LoadExtended
                        | PtrFn::StoreExtended => {
                            return err(format!(
                                "`core::ptr::{}` reached lowering unelaborated",
                                func.as_str()
                            ));
                        }
                    };
                    Ok(Some(self.append(block, built)))
                }
                IntrinsicOp::ConstSeq { func } => {
                    use reussir_core::intrinsic::ConstSeqFn;
                    let mut operands = Vec::with_capacity(args.len());
                    for a in args.iter() {
                        let v = self.expr(block, env, a)?.ok_or_else(|| {
                            LoweringError("intrinsic operand produced no value".into())
                        })?;
                        operands.push(v);
                    }
                    // The dialect ops speak `index`; the surface speaks `u64`.
                    match func {
                        ConstSeqFn::Len => {
                            let len = self.append(
                                block,
                                builders::const_seq_len(self.context, operands[0], loc),
                            );
                            let u64_ty = IntegerType::new(self.context, 64).into();
                            Ok(Some(
                                self.append(block, arith::index_castui(len, u64_ty, loc)),
                            ))
                        }
                        ConstSeqFn::Get => {
                            let index_ty = Type::index(self.context);
                            let index =
                                self.append(block, arith::index_castui(operands[1], index_ty, loc));
                            let elem = self.tys.mlir_ty(e.ty)?;
                            Ok(Some(self.append(
                                block,
                                builders::const_seq_get(operands[0], index, elem, loc),
                            )))
                        }
                    }
                }
                IntrinsicOp::Str { func } => {
                    use reussir_core::intrinsic::StrFn;
                    let mut operands = Vec::with_capacity(args.len());
                    for a in args.iter() {
                        let v = self.expr(block, env, a)?.ok_or_else(|| {
                            LoweringError("intrinsic operand produced no value".into())
                        })?;
                        operands.push(v);
                    }
                    // The dialect ops speak `index`; the surface speaks `u64`.
                    let index_ty = Type::index(self.context);
                    match func {
                        StrFn::Len => {
                            let len = self
                                .append(block, builders::str_len(self.context, operands[0], loc));
                            let u64_ty = IntegerType::new(self.context, 64).into();
                            Ok(Some(
                                self.append(block, arith::index_castui(len, u64_ty, loc)),
                            ))
                        }
                        StrFn::ByteAt => {
                            let index =
                                self.append(block, arith::index_castui(operands[1], index_ty, loc));
                            Ok(Some(self.append(
                                block,
                                builders::str_byte_at(self.context, operands[0], index, loc),
                            )))
                        }
                        StrFn::UnsafeDataPtr => Ok(Some(self.append(
                            block,
                            builders::str_data_ptr(self.context, operands[0], loc),
                        ))),
                        StrFn::Slice => {
                            let offset =
                                self.append(block, arith::index_castui(operands[1], index_ty, loc));
                            let result = self.tys.mlir_ty(e.ty)?;
                            Ok(Some(self.append(
                                block,
                                builders::str_slice(operands[0], offset, result, loc),
                            )))
                        }
                    }
                }
            },
            Cmp(l, op, r) => self.cmp(block, env, l, *op, r).map(Some),
            Cast(x, t) => self.cast(block, env, x, *t),
            TypeOffset(t) => {
                let element = match t.kind() {
                    TyKind::Simd { .. } => self.simd_memory(*t)?.0,
                    _ => self.tys.mlir_ty(*t)?,
                };
                let result = self.tys.mlir_ty(e.ty)?;
                Ok(Some(self.append(
                    block,
                    builders::ptr_type_offset(self.context, element, result, self.loc()),
                )))
            }
            If(c, t, f) => {
                if env.is_kernel {
                    return Err(LoweringError::at_source(
                        "a kernel conditional must use kernel SSA lowering",
                        self.cur_file.get(),
                        e.span,
                    ));
                }
                self.lower_if(block, env, c, t, f, e.ty)
            }
            Seq(items) => {
                let mut last = None;
                for item in items.iter() {
                    last = self.expr(block, env, item)?;
                }
                Ok(last)
            }
            Let { var, name, value } => {
                self.bind_var_ty(*var, value.ty);
                if let Some(v) = self.expr(block, env, value)? {
                    self.tag_local(v, *name, value.ty);
                    env.vars.insert(*var, v);
                }
                Ok(None)
            }
            Launch { callee: _, args } => self.launch(block, env, e, args).map(Some),
            Call {
                callee,
                args,
                regional,
            } => {
                let function = self.functions.get(callee).copied();
                if function.is_some_and(|function| function.is_kernel) {
                    return Err(LoweringError::at_source(
                        "kernel launching is not available; a host-to-kernel call cannot be lowered as an ordinary function call",
                        self.cur_file.get(),
                        e.span,
                    ));
                }
                // A `regional` callee takes the enclosing region as an implicit
                // leading argument.
                let region = if *regional {
                    Some(env.region.ok_or_else(|| {
                        LoweringError("regional call outside a region scope".into())
                    })?)
                } else {
                    None
                };
                if let Some(function) = function
                    && let Some(body) = self.substituted_body(function)
                {
                    if args.len() != function.params.len() {
                        return err("call argument count does not match the signature");
                    }
                    // Argument evaluation belongs to the caller. Ownership of
                    // the bound values belongs to a fresh callee frame, with
                    // the same analysis as a separately emitted function.
                    let mut arguments = Vec::with_capacity(args.len());
                    for arg in args.iter() {
                        arguments.push(self.expr(block, env, arg)?);
                    }
                    // Only the state of a function is swapped. Restore it on
                    // errors as well.
                    let ownership = self
                        .substituted_ownership
                        .borrow_mut()
                        .entry(function.symbol)
                        .or_insert_with(|| {
                            Rc::new(analyze_function(self.tcx, function, &self.records))
                        })
                        .clone();
                    let saved_ownership = self.ownership.replace(ownership);
                    let saved_vars = self.var_tys.replace(FxHashMap::default());
                    let saved_temps = self.temp_tys.replace(FxHashMap::default());
                    let saved_file = self.cur_file.replace(function.file);
                    let saved_symbol = self.cur_symbol.replace(Some(function.symbol));
                    let saved_scope = self.scope.replace(self.callee_scope(function));
                    self.substitutions.borrow_mut().active.push(function.symbol);
                    let result = (|| {
                        self.tag_arguments(function, arguments.iter().copied().flatten());
                        let mut frame = Env::new(region, false);
                        for (parameter, argument) in function.params.iter().zip(arguments) {
                            self.bind_var_ty(parameter.var, parameter.ty);
                            match argument {
                                Some(value)
                                    if !is_unit(parameter.ty)
                                        && value.r#type() == self.tys.mlir_ty(parameter.ty)? =>
                                {
                                    frame.vars.insert(parameter.var, value);
                                }
                                None if is_unit(parameter.ty) => {}
                                _ => {
                                    return err("call argument type does not match the signature");
                                }
                            }
                        }
                        self.expr(block, &mut frame, body)
                    })();
                    self.substitutions.borrow_mut().active.pop();
                    self.cur_file.set(saved_file);
                    self.cur_symbol.set(saved_symbol);
                    self.scope.set(saved_scope);
                    self.temp_tys.replace(saved_temps);
                    self.var_tys.replace(saved_vars);
                    self.ownership.replace(saved_ownership);
                    return result;
                }
                self.use_function(*callee);
                let mut operands = Vec::with_capacity(args.len() + usize::from(*regional));
                operands.extend(region);
                // Erasure does not erase evaluation: unit-valued arguments
                // still run in source order before the call.
                for a in args.iter() {
                    match self.expr(block, env, a)? {
                        Some(value) => operands.push(value),
                        None if is_unit(a.ty) => {}
                        None => return err("non-unit call argument produced no value"),
                    }
                }
                let result_tys = if is_unit(e.ty) {
                    Vec::new()
                } else {
                    vec![self.tys.mlir_ty(e.ty)?]
                };
                let symbol =
                    FlatSymbolRefAttribute::new(self.context, self.program.symbol(*callee));
                let op = block.append_operation(func::call(
                    self.context,
                    symbol,
                    &operands,
                    &result_tys,
                    loc,
                ));
                if is_unit(e.ty) {
                    Ok(None)
                } else {
                    Ok(Some(op.result(0).unwrap().into()))
                }
            }
            RegionRun(body) => self.region_run(block, env, body, e.ty),
            Proj(base, path) => {
                let value = self.proj(block, env, base, path)?;
                Ok(if is_unit(e.ty) { None } else { Some(value) })
            }
            Assign(dst, field, src) => {
                self.assign(block, env, dst, *field, src)?;
                Ok(None)
            }
            Match(scrut, tree) => self.lower_match(block, env, e, scrut, tree),
            Ctor { args, .. } => self.compound(block, env, e, args).map(Some),
            Variant { variant, args, .. } if e.ty.bigint().is_some() => {
                self.bigint_ctor(block, env, e, *variant, args).map(Some)
            }
            Variant { variant, args, .. } => self.variant(block, env, e, *variant, args).map(Some),
            NullableCall(inner) => self.nullable_call(block, env, e, *inner).map(Some),
            Closure(c) => {
                let atomic = e.ty.closure().is_some_and(|(.., atomic)| atomic);
                self.closure(block, env, c, atomic).map(Some)
            }
            ClosureCall { target, args } => self.closure_call(block, env, target, args),
            ArrayOp { op, args } => self.lower_array_op(block, env, e, *op, args),
            // Frontend-complete, backend-pending (*agentic-note*: design-tensor-kernels):
            // the tensor boundary ops lower to array views / linalg once the
            // bufferization stages land in the pipeline.
            Async(_) => err("async blocks are only available inside kernels"),
            TensorOp { .. } => err("tensor operations do not lower yet"),
            GlobalStr(token) => self.global_str(block, e, *token).map(Some),
            ConstSeq(elems) => {
                let symbol = self.const_seq_symbol(e.ty, elems)?;
                let ty = self.tys.mlir_ty(e.ty)?;
                Ok(Some(self.append(
                    block,
                    builders::const_seq_literal(self.context, &symbol, ty, loc),
                )))
            }
            Poison => err("poison expression reached lowering"),
        }
    }

    fn global_str<'b>(
        &self,
        block: &'b Block<'c>,
        e: &Expr<'tcx>,
        token: StringToken,
    ) -> Result<Value<'c, 'b>> {
        let ty = self.tys.mlir_ty(e.ty)?;
        Ok(self.append(
            block,
            builders::str_literal(self.context, &token.mangle(), ty, self.loc()),
        ))
    }

    /// The `reussir.const_seq.global`s denoting a `ConstSeq<T>` constant:
    /// the symbol of the sequence's own global, with every global it needs
    /// appended to `globals`, a nested sequence's before the one referencing
    /// it. Symbols are content-addressed (like a string literal's), so every
    /// use of equal data in a module shares one global.
    ///
    /// A sequence of scalars is a dense payload, which implies the sequence
    /// type. A sequence of aggregates names its type and lists its elements
    /// in an array payload (see the dialect op): a scalar as a typed
    /// attribute, a nested sequence as its global's symbol, a compound
    /// record as the array of its field values, and a variant as
    /// `[tag, [payload fields]]`.
    pub(super) fn const_seq_globals(
        &self,
        ty: Ty<'tcx>,
        elems: &[ConstValue<'tcx>],
        globals: &mut Vec<ConstSeqGlobal<'c>>,
    ) -> Result<String> {
        let TyKind::ConstSeq(elem_ty) = *ty.kind() else {
            return err("constant sequence with a non-`ConstSeq` type");
        };
        let elem_mlir = self.tys.mlir_ty(elem_ty)?;
        let (seq_type, payload) = if is_const_scalar_ty(elem_ty) {
            let mut texts = Vec::with_capacity(elems.len());
            for elem in elems {
                texts.push(self.const_scalar_text(elem, elem_ty)?);
            }
            let payload = if texts.is_empty() {
                format!("dense<> : tensor<0x{elem_mlir}>")
            } else {
                format!(
                    "dense<[{}]> : tensor<{}x{elem_mlir}>",
                    texts.join(", "),
                    texts.len()
                )
            };
            (None, payload)
        } else {
            let mut texts = Vec::with_capacity(elems.len());
            for elem in elems {
                texts.push(self.const_value_text(elem, elem_ty, globals)?);
            }
            let seq_type = self.tys.mlir_ty(ty)?;
            (Some(seq_type), format!("[{}]", texts.join(", ")))
        };
        let attr = Attribute::parse(self.context, &payload).ok_or_else(|| {
            LoweringError(format!("could not build constant sequence `{payload}`").into())
        })?;
        // The type is part of the identity: equal element lists of different
        // record types are different data.
        let identity = match seq_type {
            Some(seq_type) => format!("{seq_type} = {payload}"),
            None => payload,
        };
        let symbol = StringToken::hash(identity.as_bytes()).mangle_in("REUSSIR_CONST_SEQ");
        globals.push(ConstSeqGlobal {
            symbol: symbol.clone(),
            seq_type,
            payload: attr,
        });
        Ok(symbol)
    }

    /// The symbol of the global denoting a `ConstSeq<T>` constant
    /// ([`Self::const_seq_globals`]).
    fn const_seq_symbol(&self, ty: Ty<'tcx>, elems: &[ConstValue<'tcx>]) -> Result<String> {
        self.const_seq_globals(ty, elems, &mut Vec::new())
    }

    /// A constant of the aggregate-sequence element form, as attribute text.
    fn const_value_text(
        &self,
        value: &ConstValue<'tcx>,
        ty: Ty<'tcx>,
        globals: &mut Vec<ConstSeqGlobal<'c>>,
    ) -> Result<String> {
        match value {
            ConstValue::Scalar(_) => {
                let text = self.const_scalar_text(value, ty)?;
                // A typed attribute; `true`/`false` are typed already.
                if matches!(ty.kind(), TyKind::Bool) {
                    Ok(text)
                } else {
                    Ok(format!("{text} : {}", self.tys.mlir_ty(ty)?))
                }
            }
            ConstValue::Seq { elems, .. } => {
                Ok(format!("@{}", self.const_seq_globals(ty, elems, globals)?))
            }
            ConstValue::Record {
                def,
                variant,
                fields,
            } => {
                // A constant record is not generic, so its instance is the
                // definition's only one.
                let record_ty = self.tcx.mk_record(*def, &[], Flexivity::Irrelevant);
                let rec = self
                    .tys
                    .record_of(record_ty)
                    .ok_or_else(|| LoweringError("constant record has no layout".into()))?;
                let field_tys: Vec<Ty<'tcx>> = match (rec.layout, variant) {
                    (mir::RecordLayout::Compound(_, members), None) => {
                        members.iter().map(|m| m.ty).collect()
                    }
                    (mir::RecordLayout::Variant(variants), Some(v)) => variants[*v].fields.to_vec(),
                    _ => return err("constant record value does not match its layout"),
                };
                let mut texts = Vec::with_capacity(fields.len());
                for (field, field_ty) in fields.iter().zip(field_tys) {
                    texts.push(self.const_value_text(field, field_ty, globals)?);
                }
                let fields = format!("[{}]", texts.join(", "));
                Ok(match variant {
                    None => fields,
                    Some(v) => format!("[{v}, {fields}]"),
                })
            }
        }
    }

    /// A scalar constant of type `ty` in the literal form MLIR attributes
    /// use; a float as the hexadecimal bits of its IEEE encoding.
    fn const_scalar_text(&self, value: &ConstValue<'tcx>, ty: Ty<'tcx>) -> Result<String> {
        let ConstValue::Scalar(scalar) = value else {
            return err("constant sequence element does not fit its element type");
        };
        match (scalar, *ty.kind()) {
            (ConstScalar::Int(n), TyKind::Int(int_ty)) if literal::int_fits(n, int_ty) => {
                Ok(n.to_string())
            }
            (ConstScalar::Float(f), TyKind::Fp(fp)) => {
                let (exp_bits, mant_bits) = literal::ieee_params(fp).ok_or_else(|| {
                    LoweringError(format!("`{fp:?}` has no settled encoding").into())
                })?;
                let bits = f.to_ieee_bits(exp_bits, mant_bits).map_err(|_| {
                    LoweringError(format!("float element `{f}` overflows its type").into())
                })?;
                let digits = ((1 + exp_bits + mant_bits) as usize).div_ceil(4);
                Ok(format!("0x{bits:0digits$X}"))
            }
            (ConstScalar::Bool(b), TyKind::Bool) => Ok(b.to_string()),
            (ConstScalar::Char(c), TyKind::Char) => Ok(c.to_string()),
            _ => err("constant sequence element does not fit its element type"),
        }
    }

    fn string_payload(&self, token: StringToken) -> Result<&'p str> {
        self.string_payloads.get(&token).copied().ok_or_else(|| {
            LoweringError(
                format!(
                    "string literal payload missing for token {:?}",
                    token.words()
                )
                .into(),
            )
        })
    }

    fn tuple<'b>(
        &self,
        block: &'b Block<'c>,
        env: &mut Env<'c, 'b, 'tcx>,
        ty: Ty<'tcx>,
        fields: &[Expr<'tcx>],
    ) -> Result<Value<'c, 'b>> {
        let TyKind::Tuple(types) = ty.kind() else {
            return err("tuple expression has a non-tuple type");
        };
        if types.len() != fields.len() || types.iter().zip(fields).any(|(&ty, f)| ty != f.ty) {
            return err("tuple expression fields do not match its annotated tuple type");
        }
        let payload_ty = self.tys.mlir_ty(ty)?;
        let mut operands = Vec::with_capacity(fields.len());
        for field in fields {
            let value = self.expr(block, env, field)?;
            operands.push(match value {
                Some(value) => value,
                None if is_unit(field.ty) => self.append(
                    block,
                    builders::record_compound(&[], self.tys.storage_ty(field.ty)?, self.loc()),
                ),
                None => return err("tuple field did not produce a value"),
            });
        }
        Ok(self.append(
            block,
            builders::record_compound(&operands, payload_ty, self.loc()),
        ))
    }

    /// Construct a record from its (declaration-ordered) field args.
    ///
    /// The fields are packed into the inline record payload with
    /// `reussir.record.compound`, which [`box_record`](Self::box_record) then
    /// boxes according to the record's management — a `[value]` record stays
    /// inline, a `[shared]` record is heap-boxed, and a `[regional]` record is
    /// region-allocated.
    fn compound<'b>(
        &self,
        block: &'b Block<'c>,
        env: &mut Env<'c, 'b, 'tcx>,
        e: &Expr<'tcx>,
        args: &[Expr<'tcx>],
    ) -> Result<Value<'c, 'b>> {
        let loc = self.loc();
        let payload_ty = self.tys.record_inner_of(e.ty)?;
        let mut operands = Vec::with_capacity(args.len());
        for a in args.iter() {
            operands.push(
                self.expr(block, env, a)?
                    .ok_or_else(|| LoweringError("record field is unit".into()))?,
            );
        }
        let payload = self.append(block, builders::record_compound(&operands, payload_ty, loc));
        self.box_record(block, env, e, payload, payload_ty)
    }

    /// Construct an enum value: select a case by tag and supply its payload.
    ///
    /// The case's fields are packed into the `{enum}::{case}` payload compound
    /// with `reussir.record.compound` (an empty compound for a fieldless case),
    /// which `reussir.record.variant [tag]` then tags into the enum's variant
    /// record. [`box_record`](Self::box_record) then boxes the tagged value per
    /// the enum's management (the rc-create fusion pass later folds the
    /// `record.compound` + `record.variant` + `rc.create` chain into a single
    /// `reussir.rc.create_variant` allocation).
    fn variant<'b>(
        &self,
        block: &'b Block<'c>,
        env: &mut Env<'c, 'b, 'tcx>,
        e: &Expr<'tcx>,
        variant: usize,
        args: &[Expr<'tcx>],
    ) -> Result<Value<'c, 'b>> {
        let loc = self.loc();
        let variant_ty = self.tys.record_inner_of(e.ty)?;
        let payload_ty = self.tys.variant_payload_of(e.ty, variant)?;
        let mut operands = Vec::with_capacity(args.len());
        for a in args.iter() {
            operands.push(
                self.expr(block, env, a)?
                    .ok_or_else(|| LoweringError("variant field is unit".into()))?,
            );
        }
        let payload = self.append(block, builders::record_compound(&operands, payload_ty, loc));
        let tagged = self.append(
            block,
            builders::record_variant(self.context, variant, payload, variant_ty, loc),
        );
        self.box_record(block, env, e, tagged, variant_ty)
    }

    /// Box a freshly-built record payload according to the record's management.
    ///
    /// A `[value]` record is held inline (the payload is the value). A `[shared]`
    /// record is heap-boxed into a fresh `!reussir.rc<…, shared>` with
    /// `reussir.rc.create`. A `[regional]` record is region-allocated: it is
    /// boxed into a `flex` `rc` pointer with `reussir.rc.create … region(%r)`,
    /// which both makes its fields mutable and ties its lifetime to the enclosing
    /// region (the region patterns pass freezes it to `rigid` where it escapes).
    fn box_record<'b>(
        &self,
        block: &'b Block<'c>,
        env: &Env<'c, 'b, 'tcx>,
        e: &Expr<'tcx>,
        payload: Value<'c, 'b>,
        inner_ty: Type<'c>,
    ) -> Result<Value<'c, 'b>> {
        let loc = self.loc();
        if matches!(e.ty.kind(), TyKind::Arc(_)) {
            // An arc'd constructor allocates its box atomically counted from
            // birth (`!reussir.rc<…, shared atomic>`); everything else about
            // the payload is the plain shared record's.
            let rc_ty = self.tys.mlir_ty(e.ty)?;
            Ok(self.append(
                block,
                builders::rc_create(self.context, payload, rc_ty, loc),
            ))
        } else if self.tys.is_shared_record(e.ty) {
            let rc_ty = self.tys.rc_type(inner_ty);
            Ok(self.append(
                block,
                builders::rc_create(self.context, payload, rc_ty, loc),
            ))
        } else if self.tys.is_regional_record(e.ty) {
            // A regional record is constructed region-local, so its box is always
            // `flex`; the frozen `rigid` form only arises later, at region exit.
            let cap = regional_capability(e.ty)?;
            if cap != ReussirCapability::Flex {
                return err("a regional record is constructed flex, but its type is not flex");
            }
            let region = env.region.ok_or_else(|| {
                LoweringError("regional record constructed outside a region scope".into())
            })?;
            let rc_ty = self.tys.rc_type_with_cap(inner_ty, cap);
            Ok(self.append(
                block,
                builders::rc_create_in_region(self.context, payload, region, rc_ty, loc),
            ))
        } else {
            Ok(payload)
        }
    }

    /// The body that replaces a call to `function` in the current block. Two
    /// bodies need their own function: a launch is outlined one time for its
    /// function, and a `region.run` cannot enclose another one.
    fn substituted_body(&self, function: &mir::Function<'tcx>) -> Option<&'tcx Expr<'tcx>> {
        if self.keep_calls {
            return None;
        }
        self.substitutions.borrow_mut().body(function, |shape| {
            !shape.has_launch && !(shape.has_region_run && self.in_region_run.get())
        })
    }

    /// Lower a `region-run` scope to `reussir.region.run`.
    ///
    /// The body lowers into a fresh region whose entry block takes the arena
    /// handle (`!reussir.region`) as its single argument; that handle is threaded
    /// as the region for the body, so regional constructions inside allocate into
    /// it. The body terminates with `reussir.region.yield`, carrying its result
    /// out — a `flex` (region-local) result is frozen to `rigid` as it escapes
    /// (the region patterns pass inserts the freeze).
    fn region_run<'b>(
        &self,
        block: &'b Block<'c>,
        env: &mut Env<'c, 'b, 'tcx>,
        body: &Expr<'tcx>,
        ty: Ty<'tcx>,
    ) -> Result<Option<Value<'c, 'b>>> {
        let loc = self.loc();
        let unit = is_unit(ty);
        let result_ty = if unit {
            None
        } else {
            Some(self.tys.mlir_ty(ty)?)
        };
        let region_ty = self.tys.region_type();
        let body_block = Block::new(&[(region_ty, loc)]);
        let region_arg: Value<'c, '_> = body_block
            .argument(0)
            .map_err(|e| LoweringError(format!("missing region argument: {e}").into()))?
            .into();
        // The body sees the enclosing locals but allocates into this region's own
        // arena handle; its bindings and the swapped-in region are rewound when
        // the scope returns, before the block is moved into its region below.
        let saved_in_region_run = self.in_region_run.replace(true);
        let lowered = env.subscope(|scope| {
            scope.region = Some(region_arg);
            let value = self.expr(&body_block, scope, body)?;
            if unit {
                body_block.append_operation(builders::region_yield(None, loc));
            } else {
                let v =
                    value.ok_or_else(|| LoweringError("region body produced no value".into()))?;
                body_block.append_operation(builders::region_yield(Some(v), loc));
            }
            Ok::<_, LoweringError>(())
        });
        self.in_region_run.set(saved_in_region_run);
        lowered?;
        let body_region = Region::new();
        body_region.append_block(body_block);
        let op = block.append_operation(builders::region_run(result_ty, body_region, loc));
        if unit {
            Ok(None)
        } else {
            Ok(Some(op.result(0).unwrap().into()))
        }
    }

    /// Lower `dst->field := src` — store into a mutable `[field]` link.
    ///
    /// Mutation is only legal on a region-local `flex` regional record, so the
    /// destination is borrowed at `flex` capability, the `[field]` slot is
    /// projected out to a writable `field`-capability reference, and the source
    /// (a `nullable<rc<…>>` value) is stored into it.
    fn assign<'b>(
        &self,
        block: &'b Block<'c>,
        env: &mut Env<'c, 'b, 'tcx>,
        dst: &Expr<'tcx>,
        field: u32,
        src: &Expr<'tcx>,
    ) -> Result<()> {
        let loc = self.loc();
        let dst_val = self
            .expr(block, env, dst)?
            .ok_or_else(|| LoweringError("assignment target is unit".into()))?;
        if regional_capability(dst.ty)? != ReussirCapability::Flex {
            return err("assignment target is not a mutable (flex) regional record");
        }
        let inner = self.tys.record_inner_of(dst.ty)?;
        let ref_ty = self.tys.ref_type_with_cap(inner, ReussirCapability::Flex);
        let borrowed = self.append(
            block,
            dialect::rc_borrow(self.context, ref_ty, dst_val, loc).into(),
        );
        // A `[field]` assignment target is regional; regional boxes are never
        // atomic (*agentic-note*: design-thread-safety-s6 — regions and threads do not mix).
        let proj = self.projected_member(dst.ty, ReussirCapability::Flex, false, field)?;
        let field_ref_ty = self.tys.ref_type_with_cap(proj.elem_ty, proj.proj_cap);
        let index = IntegerAttribute::new(Type::index(self.context), i64::from(field));
        let field_ref = self.append(
            block,
            dialect::ref_project(self.context, field_ref_ty, borrowed, index, loc).into(),
        );
        let src_val = self
            .expr(block, env, src)?
            .ok_or_else(|| LoweringError("assignment source is unit".into()))?;
        block.append_operation(dialect::ref_store(self.context, field_ref, src_val, loc).into());
        Ok(())
    }

    /// Lower a nullable constructor (`Nullable::NonNull(e)` or `Nullable::Null`)
    /// to `reussir.nullable.create`, wrapping the pointer value (or building the
    /// null pointer when there is no inner expression).
    fn nullable_call<'b>(
        &self,
        block: &'b Block<'c>,
        env: &mut Env<'c, 'b, 'tcx>,
        e: &Expr<'tcx>,
        inner: Option<&'tcx Expr<'tcx>>,
    ) -> Result<Value<'c, 'b>> {
        let loc = self.loc();
        let result_ty = self.tys.mlir_ty(e.ty)?;
        let value = match inner {
            Some(x) => Some(
                self.expr(block, env, x)?
                    .ok_or_else(|| LoweringError("nullable payload is unit".into()))?,
            ),
            None => None,
        };
        Ok(self.append(block, builders::nullable_create(value, result_ty, loc)))
    }

    /// Lower a closure creation.
    ///
    /// The runtime closure has no separate capture environment: captures and
    /// parameters share one input list with the captures leading, so a closure
    /// lowers to a shared `rc<closure<(captures ++ params) -> ret>>` built inline
    /// (`reussir.closure.create` with a body region), and each captured value is
    /// then supplied with one `reussir.closure.apply`, leaving the user-visible
    /// `rc<closure<params -> ret>>`.
    ///
    /// The body region is `IsolatedFromAbove`: its block arguments *are* the
    /// closure inputs (captures then parameters), so it is lowered in a fresh
    /// environment that binds them to those arguments and inherits no enclosing
    /// region — a closure cannot capture a `flex`/region-local value, so the body
    /// never allocates into the creator's region. The reference-count ops the
    /// ownership analysis placed for the captures (a `dup` before this node for
    /// each still-live captured `rc`) and inside the body ride on the surrounding
    /// [`expr`](Self::expr) walk as usual.
    ///
    /// `atomic` is the `Arc` coloring of the closure: the created box and
    /// each residual after a capture are then counted atomically.
    fn closure<'b>(
        &self,
        block: &'b Block<'c>,
        env: &mut Env<'c, 'b, 'tcx>,
        c: &mir::ClosureExpr<'tcx>,
        atomic: bool,
    ) -> Result<Value<'c, 'b>> {
        let loc = self.loc();
        let ret = c.body.ty;
        // Physical inputs: non-unit captures followed by non-unit parameters.
        // Unit variables remain valueless in the body environment.
        let inputs: Vec<(VarId, Ty<'tcx>)> = c
            .captures
            .iter()
            .chain(c.params.iter())
            .filter(|(_, ty)| !is_unit(*ty))
            .copied()
            .collect();
        let input_tys: Vec<Ty<'tcx>> = inputs.iter().map(|&(_, t)| t).collect();
        let created_ty = self.tys.closure_type_in(&input_tys, ret, atomic)?;

        // The body block takes one argument per closure input, in order.
        let arg_mlir = input_tys
            .iter()
            .map(|&t| self.tys.mlir_ty(t))
            .collect::<Result<Vec<_>>>()?;
        let block_args: SmallVec<[(Type<'c>, Location<'c>); 8]> =
            arg_mlir.iter().map(|t| (*t, loc)).collect();
        let body_block = Block::new(&block_args);
        let mut body_env = Env::new(None, false);
        for (i, &(var, ty)) in inputs.iter().enumerate() {
            let arg = body_block
                .argument(i)
                .map_err(|e| LoweringError(format!("missing closure body argument: {e}").into()))?;
            body_env.vars.insert(var, arg.into());
            self.bind_var_ty(var, ty);
        }
        let value = self.expr(&body_block, &mut body_env, c.body)?;
        if is_unit(ret) {
            body_block.append_operation(builders::closure_yield(None, loc));
        } else {
            let v = value.ok_or_else(|| LoweringError("closure body produced no value".into()))?;
            body_block.append_operation(builders::closure_yield(Some(v), loc));
        }
        let body_region = Region::new();
        body_region.append_block(body_block);
        let mut created = builders::closure_create(created_ty, body_region, loc);
        if let Some(symbol) = self.cur_symbol.get() {
            created.set_attribute(
                "reussir.coverage_origin",
                StringAttribute::new(self.context, self.program.symbol(symbol)).into(),
            );
        }
        let mut closure = self.append(block, created);

        // Supply the captured values, consuming the leading inputs in order; each
        // apply drops one input, so after capture `i` the residual closure keeps
        // `input_tys[i + 1..]` — a slice of the original inputs, no per-step shift.
        for (i, &(var, _)) in c
            .captures
            .iter()
            .filter(|(_, ty)| !is_unit(*ty))
            .enumerate()
        {
            let cap_val = env.vars.get(&var).copied().ok_or_else(|| {
                LoweringError(format!("unbound captured variable {var:?}").into())
            })?;
            let applied_ty = self.tys.closure_type_in(&input_tys[i + 1..], ret, atomic)?;
            closure = self.append(
                block,
                builders::closure_apply(cap_val, closure, applied_ty, loc),
            );
        }
        Ok(closure)
    }

    /// Lower a closure call `target(args)`.
    ///
    /// The target lowers to `rc<closure<params -> ret>>`; each argument is
    /// supplied with a `reussir.closure.apply` that consumes the leading input.
    /// A partial application (fewer arguments than parameters) stops at the
    /// residual closure; a full application evaluates it with
    /// `reussir.closure.eval` and produces the result (`None` for a unit return).
    ///
    /// Both `apply` (which writes into the closure box in place) and `eval` (which
    /// hands the box's payload to the body as owned, to be consumed) are only
    /// sound on a uniquely-owned closure. The target here is an arbitrary closure
    /// value that may be shared (the ownership analysis hands us one owned
    /// reference, dup'ing it when the closure is reused), so it is always first
    /// passed through `reussir.closure.uniqify`, which deep-clones it when it is
    /// shared and returns it as-is when unique. (The capture-application in
    /// [`closure`](Self::closure) needs no uniqify because it feeds directly from
    /// `closure.create`, which is already unique.)
    fn closure_call<'b>(
        &self,
        block: &'b Block<'c>,
        env: &mut Env<'c, 'b, 'tcx>,
        target: &Expr<'tcx>,
        args: &'tcx [Expr<'tcx>],
    ) -> Result<Option<Value<'c, 'b>>> {
        let loc = self.loc();
        let Some((params, ret, atomic)) = target.ty.closure() else {
            return err("closure call target is not a closure");
        };
        let closure_val = self
            .expr(block, env, target)?
            .ok_or_else(|| LoweringError("closure call target is unit".into()))?;
        // Make the target unique before touching it. `apply` writes its argument
        // into the closure box in place, and `eval` hands the box's payload (the
        // values applied by earlier, possibly-curried applications) to the body as
        // owned — the body consumes them. A shared closure is referenced by other
        // holders that still own that same payload, so applying to *or* evaluating
        // it in place would corrupt or double-free their values. This is needed
        // even for a zero-argument (eval-only) call, since the target may already
        // carry payload. `uniqify` deep-clones a shared closure and is a no-op on
        // a unique one.
        let target_ty = self.tys.mlir_ty(target.ty)?;
        let mut closure = self.append(
            block,
            builders::closure_uniqify(closure_val, target_ty, loc),
        );
        for (i, a) in args.iter().enumerate() {
            // Source arity controls partial application, even when an argument
            // has no physical input slot. Its effects still execute here.
            let arg_val = match self.expr(block, env, a)? {
                Some(value) => value,
                None if is_unit(a.ty) => continue,
                None => return err("non-unit closure argument produced no value"),
            };
            // Apply consumes the leading input, so after argument `i` the residual
            // closure keeps `params[i + 1..]` — a slice of the original parameters,
            // no per-step shift or copy.
            let applied_ty = self.tys.closure_type_in(&params[i + 1..], ret, atomic)?;
            closure = self.append(
                block,
                builders::closure_apply(arg_val, closure, applied_ty, loc),
            );
        }
        // A partial application leaves a closure value; only a fully-applied
        // closure (every parameter supplied) is evaluated. Comparing arities
        // rather than inspecting the result type stays correct when `ret` is
        // itself a closure type.
        if args.len() < params.len() {
            return Ok(Some(closure));
        }
        let result_ty = if is_unit(ret) {
            None
        } else {
            Some(self.tys.mlir_ty(ret)?)
        };
        let op = block.append_operation(builders::closure_eval(closure, result_ty, loc));
        if result_ty.is_some() {
            Ok(Some(op.result(0).unwrap().into()))
        } else {
            Ok(None)
        }
    }

    // --- Pattern matching ---------------------------------------------------

    /// Lower a `match`: evaluate the scrutinee once, then walk the compiled
    /// decision tree, dispatching enums to `reussir.record.dispatch`, booleans and
    /// integers to `scf.if`, and materializing each leaf's variable bindings by
    /// projecting the scrutinee along their paths.
    ///
    /// The scrutinee is **borrowed** (its reference-count settlement — a per-arm
    /// drop when it dies in the match — is placed by the ownership pass at each
    /// leaf, keyed to the scrutinee's own id for a temporary or to its variable).
    /// It is recorded as the root [`Anchor`] at the empty path so every binding
    /// and nested switch resolves its path from the nearest already-materialized
    /// point; a dispatch arm narrows that anchor to the case payload it receives.
    fn lower_match<'b>(
        &self,
        block: &'b Block<'c>,
        env: &mut Env<'c, 'b, 'tcx>,
        e: &Expr<'tcx>,
        scrut: &Expr<'tcx>,
        tree: &DecisionTree<'tcx>,
    ) -> Result<Option<Value<'c, 'b>>> {
        let scrut_val = match self.expr(block, env, scrut)? {
            Some(value) => value,
            None if is_unit(scrut.ty) => self.append(
                block,
                builders::record_compound(&[], self.tys.storage_ty(scrut.ty)?, self.loc()),
            ),
            None => return err("match scrutinee has no value"),
        };
        // Record the scrutinee's value and type so the ownership pass's per-arm
        // drop (keyed to the scrutinee id for a non-variable scrutinee) resolves
        // it.
        let temps_mark = env.temps.len();
        let anchors_mark = env.anchors.len();
        self.remember_temp(env, scrut, scrut_val);
        let root_idx = env.anchors.len();
        env.anchors.push((
            SmallVec::new(),
            Anchor::Root {
                val: scrut_val,
                ty: scrut.ty,
            },
        ));
        // A `Nat`/`Int` scrutinee the ownership analysis gave to the match is
        // taken by its root switch.
        let moved_mark = env.moved_roots.len();
        if self.ownership.borrow().moves_scrutinee(e.id) {
            env.moved_roots.push(root_idx);
        }
        let result = self.lower_tree(block, env, root_idx, tree, e.ty);
        env.moved_roots.truncate(moved_mark);
        env.anchors.truncate(anchors_mark);
        env.temps.truncate(temps_mark);
        result
    }

    /// Lower one decision-tree node into `block`, yielding the match's result
    /// value (`None` if the match is unit-typed). `root_idx` indexes the root
    /// [`Anchor`] of the enclosing match, so a whole-scrutinee binding (path `[]`)
    /// resolves to the original scrutinee value.
    fn lower_tree<'b>(
        &self,
        block: &'b Block<'c>,
        env: &mut Env<'c, 'b, 'tcx>,
        root_idx: usize,
        tree: &DecisionTree<'tcx>,
        result_ty: Ty<'tcx>,
    ) -> Result<Option<Value<'c, 'b>>> {
        match *tree {
            DecisionTree::Leaf { body, bindings } => {
                self.lower_leaf(block, env, root_idx, body, bindings, result_ty)
            }
            DecisionTree::Guard {
                bindings,
                guard,
                success,
                failure,
            } => self.lower_guard(
                block, env, root_idx, bindings, guard, success, failure, result_ty,
            ),
            DecisionTree::Switch { scrutinee, cases } => {
                self.lower_switch(block, env, root_idx, scrutinee, cases, result_ty)
            }
            // A non-exhaustive gap or a redundant arm: both were already diagnosed
            // by the frontend, so this position is dead — a poison of the result
            // type terminates it without observing an undefined value.
            DecisionTree::Uncovered | DecisionTree::Unreachable => {
                self.poison_value(block, result_ty)
            }
        }
    }

    /// Lower a `Switch` on the sub-value at `path`, choosing the dispatch shape by
    /// the case family.
    fn lower_switch<'b>(
        &self,
        block: &'b Block<'c>,
        env: &mut Env<'c, 'b, 'tcx>,
        root_idx: usize,
        path: &[u32],
        cases: SwitchCases<'tcx>,
        result_ty: Ty<'tcx>,
    ) -> Result<Option<Value<'c, 'b>>> {
        match cases {
            SwitchCases::Ctor(subtrees) => {
                self.ctor_switch(block, env, root_idx, path, subtrees, result_ty)
            }
            SwitchCases::Bool { if_true, if_false } => {
                self.bool_switch(block, env, root_idx, path, if_true, if_false, result_ty)
            }
            SwitchCases::Int {
                cases,
                ranges,
                default,
            } => {
                let (scrut_val, scrut_ty) = self.resolve_loaded(block, env, root_idx, path)?;
                if let Some((int, atomic)) = scrut_ty.bigint() {
                    return self.bigint_switch(
                        block,
                        env,
                        (root_idx, path),
                        (scrut_val, int, atomic),
                        (cases, ranges, default),
                        result_ty,
                    );
                }
                if !ranges.is_empty() {
                    return err("range arms switch on a fixed-width integer");
                }
                self.int_switch(
                    block, env, root_idx, scrut_val, scrut_ty, cases, default, result_ty,
                )
            }
            SwitchCases::Char { cases, default } => {
                self.char_switch(block, env, root_idx, path, cases, default, result_ty)
            }
            SwitchCases::Nullable { non_null, null } => {
                self.nullable_switch(block, env, root_idx, path, non_null, null, result_ty)
            }
            SwitchCases::String { cases, default } => {
                self.string_switch(block, env, root_idx, path, cases, default, result_ty)
            }
        }
    }

    /// Lower a nullable `Switch` to `reussir.nullable.dispatch`: the non-null
    /// region's block receives the unwrapped pointer as its argument, anchored
    /// at the switch's *own* path (the payload occupies the scrutinee's
    /// occurrence — see the `Family::Nullable` compilation in
    /// `semi::pattern`); the null region receives nothing.
    #[allow(clippy::too_many_arguments)]
    fn nullable_switch<'b>(
        &self,
        block: &'b Block<'c>,
        env: &mut Env<'c, 'b, 'tcx>,
        root_idx: usize,
        path: &[u32],
        non_null: &'tcx DecisionTree<'tcx>,
        null: &'tcx DecisionTree<'tcx>,
        result_ty: Ty<'tcx>,
    ) -> Result<Option<Value<'c, 'b>>> {
        let loc = self.loc();
        let (scrut_val, scrut_ty) = self.resolve_loaded(block, env, root_idx, path)?;
        let TyKind::Nullable(inner) = *scrut_ty.kind() else {
            return err("nullable match on a non-nullable scrutinee");
        };
        let unit = is_unit(result_ty);
        let result_type = if unit {
            None
        } else {
            Some(self.tys.mlir_ty(result_ty)?)
        };

        // Non-null region: the block argument is the unwrapped pointer,
        // pushed as a fresh anchor at `path` so nested patterns in the sub-tree
        // resolve to it. The anchor keeps the nullable for a binding of it.
        let inner_mlir = self.tys.mlir_ty(inner)?;
        let non_null_block = Block::new(&[(inner_mlir, loc)]);
        let arg: Value<'c, '_> = non_null_block
            .argument(0)
            .map_err(|e| LoweringError(format!("missing dispatch block argument: {e}").into()))?
            .into();
        let anchor_path = SmallVec::<[u32; 4]>::from_slice(path);
        env.subscope(|scope| {
            scope.anchors.push((
                anchor_path,
                Anchor::NonNull {
                    val: arg,
                    ty: inner,
                    whole: (scrut_val, scrut_ty),
                },
            ));
            self.at_arm(non_null, || {
                let value =
                    self.lower_tree(&non_null_block, scope, root_idx, non_null, result_ty)?;
                non_null_block.append_operation(builders::scf_yield(value, self.loc()));
                Ok::<_, LoweringError>(())
            })
        })?;
        let non_null_region = Region::new();
        non_null_region.append_block(non_null_block);

        // Null region: no argument, no new anchor.
        let null_block = Block::new(&[]);
        env.subscope(|scope| {
            self.at_arm(null, || {
                let value = self.lower_tree(&null_block, scope, root_idx, null, result_ty)?;
                null_block.append_operation(builders::scf_yield(value, self.loc()));
                Ok::<_, LoweringError>(())
            })
        })?;
        let null_region = Region::new();
        null_region.append_block(null_block);

        let op = block.append_operation(builders::nullable_dispatch(
            scrut_val,
            result_type,
            non_null_region,
            null_region,
            loc,
        ));
        if unit {
            Ok(None)
        } else {
            Ok(Some(op.result(0).unwrap().into()))
        }
    }

    /// Lower an enum `Switch` to `reussir.record.dispatch`: one arm per variant
    /// (in tag order), each receiving a `!reussir.ref` to that variant's case
    /// payload, which becomes the narrowed anchor for the arm's sub-tree.
    fn ctor_switch<'b>(
        &self,
        block: &'b Block<'c>,
        env: &mut Env<'c, 'b, 'tcx>,
        root_idx: usize,
        path: &[u32],
        subtrees: &'tcx [DecisionTree<'tcx>],
        result_ty: Ty<'tcx>,
    ) -> Result<Option<Value<'c, 'b>>> {
        let loc = self.loc();
        // Resolve the enum once: `whole` is the un-narrowed value at this path
        // (kept in each arm's `Case` anchor for a whole-value binding), and the
        // variant reference feeds the dispatch.
        let whole = self.resolve(block, env, root_idx, path)?;
        let (variant_ref, enum_ty, cap, atomic) = self.resolve_variant_ref(block, whole)?;
        let variants = match self.tys.record_of(enum_ty).map(|r| r.layout) {
            Some(mir::RecordLayout::Variant(variants)) => variants,
            _ => return err("match scrutinee is not an enum"),
        };
        if subtrees.len() != variants.len() {
            return err("match arm count does not match the enum's variant count");
        }
        let unit = is_unit(result_ty);
        let result_type = if unit {
            None
        } else {
            Some(self.tys.mlir_ty(result_ty)?)
        };
        let mut regions = Vec::with_capacity(subtrees.len());
        let mut tags = Vec::with_capacity(subtrees.len());
        for (i, subtree) in subtrees.iter().enumerate() {
            let payload_ty = self.tys.variant_payload_of(enum_ty, i)?;
            let arg_ref_ty = self.tys.borrow_ref_type(enum_ty, payload_ty, cap);
            let arm_block = Block::new(&[(arg_ref_ty, loc)]);
            let arg: Value<'c, '_> = arm_block
                .argument(0)
                .map_err(|e| LoweringError(format!("missing dispatch arm argument: {e}").into()))?
                .into();
            let variant = &variants[i];
            let anchor_path = SmallVec::<[u32; 4]>::from_slice(path);
            env.subscope(|scope| {
                scope.anchors.push((
                    anchor_path,
                    Anchor::Case {
                        reference: arg,
                        variant,
                        cap,
                        atomic,
                        whole,
                    },
                ));
                self.at_arm(subtree, || {
                    let value = self.lower_tree(&arm_block, scope, root_idx, subtree, result_ty)?;
                    arm_block.append_operation(builders::scf_yield(value, self.loc()));
                    Ok::<_, LoweringError>(())
                })
            })?;
            let region = Region::new();
            region.append_block(arm_block);
            regions.push(region);
            tags.push(i as i64);
        }
        let op = block.append_operation(builders::record_dispatch(
            self.context,
            variant_ref,
            &tags,
            result_type,
            regions,
            loc,
        ));
        if unit {
            Ok(None)
        } else {
            Ok(Some(op.result(0).unwrap().into()))
        }
    }

    /// Lower a boolean `Switch` to `scf.if`, its condition the (loaded) `i1` at
    /// `path` and its two branches the `if_true`/`if_false` sub-trees.
    #[allow(clippy::too_many_arguments)]
    fn bool_switch<'b>(
        &self,
        block: &'b Block<'c>,
        env: &mut Env<'c, 'b, 'tcx>,
        root_idx: usize,
        path: &[u32],
        if_true: &'tcx DecisionTree<'tcx>,
        if_false: &'tcx DecisionTree<'tcx>,
        result_ty: Ty<'tcx>,
    ) -> Result<Option<Value<'c, 'b>>> {
        let loc = self.loc();
        let (cond, _) = self.resolve_loaded(block, env, root_idx, path)?;
        let unit = is_unit(result_ty);
        let result_tys = if unit {
            Vec::new()
        } else {
            vec![self.tys.mlir_ty(result_ty)?]
        };
        let then_region = self.tree_branch_region(env, root_idx, if_true, result_ty)?;
        let else_region = self.tree_branch_region(env, root_idx, if_false, result_ty)?;
        let op =
            block.append_operation(scf::r#if(cond, &result_tys, then_region, else_region, loc));
        if unit {
            Ok(None)
        } else {
            Ok(Some(op.result(0).unwrap().into()))
        }
    }

    /// Lower a character `Switch` like a ≤64-bit unsigned integer switch: the
    /// scrutinee (a 32-bit code point) casts to `index` and each code point is
    /// its own case value.
    #[allow(clippy::too_many_arguments)]
    fn char_switch<'b>(
        &self,
        block: &'b Block<'c>,
        env: &mut Env<'c, 'b, 'tcx>,
        root_idx: usize,
        path: &[u32],
        cases: &'tcx [(u32, DecisionTree<'tcx>)],
        default: &'tcx DecisionTree<'tcx>,
        result_ty: Ty<'tcx>,
    ) -> Result<Option<Value<'c, 'b>>> {
        let loc = self.loc();
        let (scrut_val, scrut_ty) = self.resolve_loaded(block, env, root_idx, path)?;
        if !matches!(scrut_ty.kind(), TyKind::Char) {
            return err("character match on a non-character scrutinee");
        }
        let index_ty = Type::index(self.context);
        let selector = self.append(block, arith::index_castui(scrut_val, index_ty, loc));
        let case_values: Vec<i64> = cases.iter().map(|(c, _)| i64::from(*c)).collect();
        self.index_switch_dispatch(
            block,
            env,
            root_idx,
            selector,
            &case_values,
            cases.iter().map(|(_, t)| t),
            default,
            result_ty,
        )
    }

    /// Lower a string `Switch`: `reussir.str.select` reduces the scrutinee to
    /// the index of the first matching pattern plus a found bit, an
    /// `arith.select` maps a miss to the slot one past the last case, and a
    /// single `scf.index_switch` dispatches — the default tree is lowered
    /// exactly once, as the switch's own (reachable) default region.
    #[allow(clippy::too_many_arguments)]
    fn string_switch<'b>(
        &self,
        block: &'b Block<'c>,
        env: &mut Env<'c, 'b, 'tcx>,
        root_idx: usize,
        path: &[u32],
        cases: &'tcx [(StringToken, DecisionTree<'tcx>)],
        default: &'tcx DecisionTree<'tcx>,
        result_ty: Ty<'tcx>,
    ) -> Result<Option<Value<'c, 'b>>> {
        let loc = self.loc();
        let (scrut_val, scrut_ty) = self.resolve_loaded(block, env, root_idx, path)?;
        if !matches!(scrut_ty.kind(), TyKind::Str) {
            return err("string match on a non-string scrutinee");
        }
        let local_ty = dialect::ty::str(self.context, ReussirLifeScope::Local);
        let local = self.append(block, builders::str_cast(scrut_val, local_ty, loc));
        let patterns: Vec<&str> = cases
            .iter()
            .map(|(token, _)| self.string_payload(*token))
            .collect::<Result<_>>()?;
        let select =
            block.append_operation(builders::str_select(self.context, local, &patterns, loc));
        let selected: Value<'c, '_> = select.result(0).unwrap().into();
        let found: Value<'c, '_> = select.result(1).unwrap().into();
        let default_slot = self.index_const(block, cases.len() as i64);
        let selector = self.append(block, arith::select(found, selected, default_slot, loc));
        let case_values: Vec<i64> = (0..cases.len() as i64).collect();
        self.index_switch_dispatch(
            block,
            env,
            root_idx,
            selector,
            &case_values,
            cases.iter().map(|(_, t)| t),
            default,
            result_ty,
        )
    }

    /// Dispatch a decision-tree switch through one `scf.index_switch`: a
    /// region per case (in `subtrees` order, keyed by `case_values`) and the
    /// `default` tree as the switch's own default region, every region
    /// terminated by `scf.yield`. Shared tail of the int/char/string switches.
    #[allow(clippy::too_many_arguments)]
    fn index_switch_dispatch<'b>(
        &self,
        block: &'b Block<'c>,
        env: &mut Env<'c, 'b, 'tcx>,
        root_idx: usize,
        selector: Value<'c, 'b>,
        case_values: &[i64],
        subtrees: impl Iterator<Item = &'tcx DecisionTree<'tcx>>,
        default: &'tcx DecisionTree<'tcx>,
        result_ty: Ty<'tcx>,
    ) -> Result<Option<Value<'c, 'b>>> {
        let unit = is_unit(result_ty);
        let result_tys = if unit {
            Vec::new()
        } else {
            vec![self.tys.mlir_ty(result_ty)?]
        };
        let mut regions = Vec::with_capacity(case_values.len() + 1);
        regions.push(self.tree_branch_region(env, root_idx, default, result_ty)?);
        for subtree in subtrees {
            regions.push(self.tree_branch_region(env, root_idx, subtree, result_ty)?);
        }
        let cases_attr = DenseI64ArrayAttribute::new(self.context, case_values);
        let op = block.append_operation(scf::index_switch(
            self.context,
            selector,
            &result_tys,
            cases_attr,
            regions,
            self.loc(),
        ));
        if unit {
            Ok(None)
        } else {
            Ok(Some(op.result(0).unwrap().into()))
        }
    }

    /// Lower an integer `Switch` to `scf.index_switch`. The case bodies always run
    /// through the switch (one region per key, `default` as its default region —
    /// the open family's fall-through), each terminated by `scf.yield`; only the
    /// switched-on value differs by scrutinee width:
    ///
    /// * width ≤ 64 — the (loaded) scrutinee round-trips through `index`
    ///   (`arith.index_cast` when signed, `arith.index_castui` when unsigned) and
    ///   each key's low 64 bits is an exact `i64` case value.
    /// * width > 64 — an `index` cannot hold the scrutinee and the keys may exceed
    ///   `i64`, so a full-width `scf.if` compare-chain first reduces the keys to a
    ///   compact selector in `[0, cases.len()]` (case `i` → `i`, no match → the
    ///   default), and the switch dispatches on that. (Keys are arbitrary
    ///   precision end to end; this arm becomes reachable once the surface
    ///   grows `i128`/`u128` type names.)
    #[allow(clippy::too_many_arguments)]
    fn int_switch<'b>(
        &self,
        block: &'b Block<'c>,
        env: &mut Env<'c, 'b, 'tcx>,
        root_idx: usize,
        scrut_val: Value<'c, 'b>,
        scrut_ty: Ty<'tcx>,
        cases: &'tcx [(&'tcx Integer, DecisionTree<'tcx>)],
        default: &'tcx DecisionTree<'tcx>,
        result_ty: Ty<'tcx>,
    ) -> Result<Option<Value<'c, 'b>>> {
        let loc = self.loc();
        let int_ty = match *scrut_ty.kind() {
            TyKind::Int(ty) => ty,
            _ => return err("integer match on a non-integer scrutinee"),
        };
        if cases.iter().any(|(key, _)| !literal::int_fits(key, int_ty)) {
            return err("integer pattern is out of range for match scrutinee");
        }
        let (IntTy::Signed(width) | IntTy::Unsigned(width)) = int_ty;
        let (selector, case_values) = if width > 64 {
            // Reduce the wide keys to a dense selector, then switch on that.
            let selector = self.wide_int_selector(block, scrut_val, scrut_ty, cases, 0)?;
            (selector, (0..cases.len() as i64).collect::<Vec<_>>())
        } else {
            let index_ty = Type::index(self.context);
            let signed = matches!(scrut_ty.kind(), TyKind::Int(IntTy::Signed(_)));
            let cast = if signed {
                arith::index_cast(scrut_val, index_ty, loc)
            } else {
                arith::index_castui(scrut_val, index_ty, loc)
            };
            let arg = self.append(block, cast);
            // The key fits its (≤64-bit) scrutinee type, so its two's
            // complement low word is the exact case value.
            (
                arg,
                cases
                    .iter()
                    .map(|(key, _)| literal::low_u64(key) as i64)
                    .collect::<Vec<_>>(),
            )
        };
        self.index_switch_dispatch(
            block,
            env,
            root_idx,
            selector,
            &case_values,
            cases.iter().map(|(_, t)| t),
            default,
            result_ty,
        )
    }

    /// Reduce a wide-integer switch to a dense `index` selector: a right-nested
    /// `scf.if` chain that tests the scrutinee against each key (full-width
    /// `arith.cmpi`) and yields that case's position `idx`, falling through to the
    /// next key on a miss and to `cases.len()` (the default's slot) when every key
    /// has been ruled out.
    fn wide_int_selector<'b>(
        &self,
        block: &'b Block<'c>,
        scrut_val: Value<'c, 'b>,
        scrut_ty: Ty<'tcx>,
        cases: &'tcx [(&'tcx Integer, DecisionTree<'tcx>)],
        idx: i64,
    ) -> Result<Value<'c, 'b>> {
        let loc = self.loc();
        let index_ty = Type::index(self.context);
        let Some(((key, _), rest)) = cases.split_first() else {
            // Every key was ruled out: select the default's slot.
            return Ok(self.index_const(block, idx));
        };
        let key_val = self.wide_int_constant(block, key, scrut_ty)?;
        let eq = self.append(
            block,
            arith::cmpi(self.context, CmpiPredicate::Eq, scrut_val, key_val, loc),
        );
        let then_block = Block::new(&[]);
        let hit = self.index_const(&then_block, idx);
        then_block.append_operation(scf::r#yield(&[hit], loc));
        let then_region = Region::new();
        then_region.append_block(then_block);
        let else_block = Block::new(&[]);
        let miss = self.wide_int_selector(&else_block, scrut_val, scrut_ty, rest, idx + 1)?;
        else_block.append_operation(scf::r#yield(&[miss], loc));
        let else_region = Region::new();
        else_region.append_block(else_block);
        let op = block.append_operation(scf::r#if(eq, &[index_ty], then_region, else_region, loc));
        Ok(op.result(0).unwrap().into())
    }

    /// An `index`-typed constant.
    fn index_const<'b>(&self, block: &'b Block<'c>, n: i64) -> Value<'c, 'b> {
        let index_ty = Type::index(self.context);
        self.append(
            block,
            arith::constant(
                self.context,
                IntegerAttribute::new(index_ty, n).into(),
                self.loc(),
            ),
        )
    }

    /// Materialize an integer constant of `ty` holding `key`, at any width.
    /// melior's `IntegerAttribute::new` takes only an `i64`, so the constant is
    /// built by parsing its textual attribute form (`<value> : iN`), which
    /// goes through MLIR's arbitrary-precision APInt.
    fn wide_int_constant<'b>(
        &self,
        block: &'b Block<'c>,
        key: &Integer,
        ty: Ty<'tcx>,
    ) -> Result<Value<'c, 'b>> {
        let loc = self.loc();
        let mlir_ty = self.tys.mlir_ty(ty)?;
        let text = format!("{key} : {mlir_ty}");
        let attr = Attribute::parse(self.context, &text).ok_or_else(|| {
            LoweringError(format!("could not build integer constant `{text}`").into())
        })?;
        Ok(self.append(block, arith::constant(self.context, attr, loc)))
    }

    /// Build an `scf.if` branch region whose body lowers a decision sub-tree and
    /// terminates with `scf.yield` (yielding its value unless the match is unit).
    fn tree_branch_region<'b>(
        &self,
        env: &mut Env<'c, 'b, 'tcx>,
        root_idx: usize,
        tree: &'tcx DecisionTree<'tcx>,
        result_ty: Ty<'tcx>,
    ) -> Result<Region<'c>> {
        let block = Block::new(&[]);
        env.subscope(|scope| {
            self.at_arm(tree, || {
                let loc = self.loc();
                let value = self.lower_tree(&block, scope, root_idx, tree, result_ty)?;
                if is_unit(result_ty) {
                    block.append_operation(scf::r#yield(&[], loc));
                } else {
                    let value = value
                        .ok_or_else(|| LoweringError("match branch produced no value".into()))?;
                    block.append_operation(scf::r#yield(&[value], loc));
                }
                Ok::<_, LoweringError>(())
            })
        })?;
        let region = Region::new();
        region.append_block(block);
        Ok(region)
    }

    /// Run `lower` and give the ops that it builds the location of the arm
    /// `tree`. Then each region of a dispatch has the span of its arm, not the
    /// span of the full `match`.
    fn at_arm<R>(&self, tree: &DecisionTree<'tcx>, lower: impl FnOnce() -> R) -> R {
        let prev = self.cur_loc.replace(self.location(arm_span(tree)));
        let result = lower();
        self.cur_loc.replace(prev);
        result
    }

    /// Lower a leaf: bind each pattern variable to the scrutinee value at its path
    /// (a whole-scrutinee binding reuses the root value; a field binding projects
    /// and loads it — the ownership pass's `dup` on the leaf retains an aliased rc
    /// field), then lower the arm body. Bindings ride the enclosing branch scope,
    /// so they are visible to the body and rewound with it.
    fn lower_leaf<'b>(
        &self,
        block: &'b Block<'c>,
        env: &mut Env<'c, 'b, 'tcx>,
        root_idx: usize,
        body: &'tcx Expr<'tcx>,
        bindings: &'tcx [(VarId, &'tcx [u32])],
        result_ty: Ty<'tcx>,
    ) -> Result<Option<Value<'c, 'b>>> {
        let _ = result_ty;
        let mut all: Vec<(VarId, &'tcx [u32])> = env
            .deferred
            .iter()
            .filter(|&&(root, _, _)| root == root_idx)
            .map(|&(_, var, path)| (var, path))
            .collect();
        all.extend_from_slice(bindings);
        let ty_of = |var| mir::var_ty(body, var);
        self.bind_pattern(block, env, root_idx, &all, Some(body), ty_of)?;
        self.settle_int_arms(block, env, root_idx);
        self.expr(block, env, body)
    }

    /// Lower a guarded arm: bind the guard's pattern variables, evaluate the guard,
    /// and branch to the `success`/`failure` sub-trees with `scf.if`. The bindings
    /// stay live across both branches (the ownership pass dups them at the guard).
    #[allow(clippy::too_many_arguments)]
    fn lower_guard<'b>(
        &self,
        block: &'b Block<'c>,
        env: &mut Env<'c, 'b, 'tcx>,
        root_idx: usize,
        bindings: &'tcx [(VarId, &'tcx [u32])],
        guard: &'tcx Expr<'tcx>,
        success: &'tcx DecisionTree<'tcx>,
        failure: &'tcx DecisionTree<'tcx>,
        result_ty: Ty<'tcx>,
    ) -> Result<Option<Value<'c, 'b>>> {
        let loc = self.loc();
        // A value a `Nat`/`Int` match produced that only the success branch
        // uses is bound there, not computed for a guard that never reads it.
        let (read, deferred): (Vec<_>, Vec<_>) = bindings.iter().partition(|&&(var, path)| {
            mir::uses_var(guard, var) || self.int_arm_value(env, root_idx, path).is_none()
        });
        let ty_of = |var| mir::var_ty(guard, var).or_else(|| mir::tree_var_ty(success, var));
        self.bind_pattern(block, env, root_idx, &read, None, ty_of)?;
        let cond = self
            .expr(block, env, guard)?
            .ok_or_else(|| LoweringError("match guard is unit".into()))?;
        let unit = is_unit(result_ty);
        let result_tys = if unit {
            Vec::new()
        } else {
            vec![self.tys.mlir_ty(result_ty)?]
        };
        let mark = env.deferred.len();
        env.deferred
            .extend(deferred.iter().map(|&(var, path)| (root_idx, var, path)));
        let then_region = self.tree_branch_region(env, root_idx, success, result_ty)?;
        env.deferred.truncate(mark);
        let else_region = self.tree_branch_region(env, root_idx, failure, result_ty)?;
        let op =
            block.append_operation(scf::r#if(cond, &result_tys, then_region, else_region, loc));
        if unit {
            Ok(None)
        } else {
            Ok(Some(op.result(0).unwrap().into()))
        }
    }

    /// Bind each `(var, path)` pattern binding into `env` by resolving the
    /// scrutinee value at `path` (its type recorded so reference-count ops keyed
    /// to the binding pick the right instruction). `ty_of` gives the type of a
    /// binding that the arm uses.
    fn bind_pattern<'b>(
        &self,
        block: &'b Block<'c>,
        env: &mut Env<'c, 'b, 'tcx>,
        root_idx: usize,
        bindings: &[(VarId, &'tcx [u32])],
        leaf_body: Option<&Expr<'tcx>>,
        ty_of: impl Fn(VarId) -> Option<Ty<'tcx>>,
    ) -> Result<()> {
        // The arm each used binding of a value a `Nat`/`Int` match produced
        // comes from: a leaf's bindings sharing an arm take it in turn, all but
        // the last one keeping it.
        let arm_of = |var: VarId, path: &[u32]| match leaf_body {
            Some(body) if !mir::uses_var(body, var) => None,
            _ => self.int_arm_value(env, root_idx, path).map(|(i, _)| i),
        };
        let arms: Vec<Option<usize>> = bindings.iter().map(|&(v, p)| arm_of(v, p)).collect();
        for (k, &(var, path)) in bindings.iter().enumerate() {
            // A value a `Nat`/`Int` match produced comes from its arm: a leaf
            // whose body uses it takes the arm's value, a guard reads it.
            if let Some(found) = self.int_arm_value(env, root_idx, path) {
                let mode = match leaf_body {
                    Some(body) if !mir::uses_var(body, var) => continue,
                    Some(_) if arms[k + 1..].contains(&arms[k]) => bigint::ArmUse::Share,
                    Some(_) => bigint::ArmUse::Take,
                    None => bigint::ArmUse::Read,
                };
                let (val, ty) = self.bind_int_arm_value(block, env, found, mode)?;
                self.bind_var_ty(var, ty);
                env.vars.insert(var, val);
                continue;
            }
            // An empty path goes through `resolve` like everything else: a
            // dispatch may have re-anchored the root's own path (a nullable
            // switch on the scrutinee binds its unwrapped payload there), and
            // the latest anchor must win over the raw root. A payload is never
            // a nullable, so a binding of a nullable type names the whole value.
            let names_nullable =
                || ty_of(var).is_some_and(|ty| matches!(ty.kind(), TyKind::Nullable(_)));
            let (val, ty) = match env.unwrapped_nullable(root_idx, path) {
                Some(whole) if names_nullable() => whole,
                _ => self.resolve_loaded(block, env, root_idx, path)?,
            };
            self.bind_var_ty(var, ty);
            env.vars.insert(var, val);
        }
        Ok(())
    }

    /// Produce a poison value of `result_ty`, or no SSA value for unit. This
    /// keeps typed control flow structurally valid after an aborting operation
    /// or at a decision-tree position proven unreachable by the frontend.
    fn poison_value<'b>(
        &self,
        block: &'b Block<'c>,
        result_ty: Ty<'tcx>,
    ) -> Result<Option<Value<'c, 'b>>> {
        if is_unit(result_ty) {
            Ok(None)
        } else {
            let ty = self.tys.mlir_ty(result_ty)?;
            Ok(Some(self.append(
                block,
                builders::poison(self.context, ty, self.loc()),
            )))
        }
    }

    /// Resolve the scrutinee sub-value at `path` to a loaded SSA value and its MIR
    /// type, projecting from the nearest anchor (see [`resolve`](Self::resolve)).
    fn resolve_loaded<'b>(
        &self,
        block: &'b Block<'c>,
        env: &Env<'c, 'b, 'tcx>,
        root_idx: usize,
        path: &[u32],
    ) -> Result<(Value<'c, 'b>, Ty<'tcx>)> {
        let cursor = self.resolve(block, env, root_idx, path)?;
        let ty = match &cursor {
            Cursor::Value { ty, .. } | Cursor::Ref { ty, .. } => *ty,
        };
        Ok((self.load_cursor(block, cursor)?, ty))
    }

    /// Turn an already-resolved enum [`Cursor`] into a `!reussir.ref` to its
    /// variant record, ready to feed `reussir.record.dispatch`: a boxed enum is
    /// borrowed, an inline `[value]` enum is spilled, and a value already reached
    /// by reference is used as-is. Returns the reference, the enum's MIR type,
    /// the reference capability, and the reference's atomic kind (which the arm
    /// payload references inherit).
    fn resolve_variant_ref<'b>(
        &self,
        block: &'b Block<'c>,
        cursor: Cursor<'c, 'b, 'tcx>,
    ) -> Result<(Value<'c, 'b>, Ty<'tcx>, ReussirCapability, bool)> {
        let loc = self.loc();
        match cursor {
            Cursor::Ref {
                val,
                ty,
                cap,
                atomic,
            } => Ok((val, ty, cap, atomic)),
            Cursor::Value { val, ty } => {
                let inner = self.tys.record_inner_of(ty)?;
                let atomic = matches!(ty.kind(), TyKind::Arc(_));
                if let Some(cap) = self.record_ref_cap(ty)? {
                    let ref_ty = self.tys.borrow_ref_type(ty, inner, cap);
                    let reference = self.append(
                        block,
                        dialect::rc_borrow(self.context, ref_ty, val, loc).into(),
                    );
                    Ok((reference, ty, cap, atomic))
                } else {
                    // A spilled reference is always at `unspecified` capability
                    // (`reussir.ref.spilled` rejects anything else); the arm
                    // payload references inherit it.
                    let cap = ReussirCapability::Unspecified;
                    let ref_ty = self.tys.unspecified_ref_type(inner);
                    let reference = self.append(
                        block,
                        dialect::ref_spilled(self.context, ref_ty, val, loc).into(),
                    );
                    Ok((reference, ty, cap, false))
                }
            }
        }
    }

    /// Resolve a scrutinee `path` to a [`Cursor`] by projecting the tail of the
    /// path from the deepest anchor that is a prefix of it (most recent on a tie,
    /// so a dispatch arm's narrowed case reference shadows the enclosing enum).
    fn resolve<'b>(
        &self,
        block: &'b Block<'c>,
        env: &Env<'c, 'b, 'tcx>,
        root_idx: usize,
        path: &[u32],
    ) -> Result<Cursor<'c, 'b, 'tcx>> {
        let mut best: Option<(usize, usize)> = None;
        // Only this match's anchors are candidates: `path` is relative to the
        // root at `root_idx`, while earlier anchors belong to *enclosing*
        // matches whose paths live in a different coordinate space (a nested
        // match's `[1]` must not hit an outer switch's `[1]` anchor).
        for (i, (anchor_path, _)) in env.anchors.iter().enumerate().skip(root_idx) {
            if anchor_path.len() <= path.len() && path[..anchor_path.len()] == anchor_path[..] {
                let take = best.is_none_or(|(_, len)| anchor_path.len() >= len);
                if take {
                    best = Some((i, anchor_path.len()));
                }
            }
        }
        let (index, prefix_len) =
            best.ok_or_else(|| LoweringError("no anchor covers the scrutinee path".into()))?;
        let suffix = &path[prefix_len..];
        match env.anchors[index].1 {
            Anchor::Root { val, ty } | Anchor::NonNull { val, ty, .. } => {
                let mut cursor = Cursor::Value { val, ty };
                for &idx in suffix {
                    cursor = self.project_one(block, cursor, idx)?;
                }
                Ok(cursor)
            }
            Anchor::Case {
                reference,
                variant,
                cap,
                atomic,
                whole,
            } => {
                // Naming the whole switched value (empty suffix): the case payload
                // has no field for "the value itself", so hand back the enum value
                // the dispatch narrowed, exactly as the un-switched anchor would.
                let Some((first, rest)) = suffix.split_first() else {
                    return Ok(whole);
                };
                let mut cursor =
                    self.project_variant_field(block, reference, variant, cap, atomic, *first)?;
                for &idx in rest {
                    cursor = self.project_one(block, cursor, idx)?;
                }
                Ok(cursor)
            }
        }
    }

    /// Project field `idx` out of a reference to a variant case payload. Mirrors
    /// [`project_ref`](Self::project_ref) but reads the field type from the
    /// variant's field list — a case payload compound has no MIR record [`Ty`] to
    /// look a layout up in, and its fields are never `[field]` links.
    fn project_variant_field<'b>(
        &self,
        block: &'b Block<'c>,
        case_ref: Value<'c, 'b>,
        variant: &'tcx mir::VariantDef<'tcx>,
        cap: ReussirCapability,
        atomic: bool,
        idx: u32,
    ) -> Result<Cursor<'c, 'b, 'tcx>> {
        let loc = self.loc();
        let field_ty = *variant
            .fields
            .get(idx as usize)
            .ok_or_else(|| LoweringError("variant field index out of range".into()))?;
        let proj = self.projected_member_of(field_ty, false, cap, atomic)?;
        let proj_ref_ty = self
            .tys
            .ref_type_in(proj.elem_ty, proj.proj_cap, proj.atomic);
        let index = IntegerAttribute::new(Type::index(self.context), i64::from(idx));
        let projected = self.append(
            block,
            dialect::ref_project(self.context, proj_ref_ty, case_ref, index, loc).into(),
        );
        if proj.is_link {
            let loaded = self.append(
                block,
                dialect::ref_load(self.context, proj.elem_ty, projected, loc).into(),
            );
            Ok(Cursor::Value {
                val: loaded,
                ty: proj.field_ty,
            })
        } else {
            Ok(Cursor::Ref {
                val: projected,
                ty: proj.field_ty,
                cap: proj.proj_cap,
                atomic: proj.atomic,
            })
        }
    }

    /// Project a chain of fields out of a record value.
    ///
    /// The walk is type-directed (see [`Cursor`]): an inline `[value]` record is
    /// read field-by-field with `reussir.record.extract`; a `[shared]` record is
    /// borrowed (`reussir.rc.borrow`) and then navigated with
    /// `reussir.ref.project`, loading (`reussir.ref.load`) wherever a value is
    /// needed — either to cross into a nested `rc` link or to materialize the
    /// final result. The result is always a loaded value; if it is itself an rc
    /// resource, the ownership analysis records the matching increment in the
    /// projection's `after` ops.
    fn proj<'b>(
        &self,
        block: &'b Block<'c>,
        env: &mut Env<'c, 'b, 'tcx>,
        base: &Expr<'tcx>,
        path: &[u32],
    ) -> Result<Value<'c, 'b>> {
        let base_val = self
            .expr(block, env, base)?
            .ok_or_else(|| LoweringError("projection base is unit".into()))?;
        // A borrow-projection through a *temporary* rr base (`foo(x).field`, not
        // `xs.field`) leaves the base owned by no variable; the ownership pass
        // frees it with a `DropValue` keyed to this `Proj` node, which resolves
        // the base's value through `env.temps`. Record it so that drop can land.
        // A `Var` root is dropped via `env.vars`, and a nested `Proj` root is
        // registered by its own recursive lowering, so neither needs this.
        if !matches!(base.kind, ExprKind::Var(_) | ExprKind::Proj(..)) {
            self.remember_temp(env, base, base_val);
        }
        let mut cursor = Cursor::Value {
            val: base_val,
            ty: base.ty,
        };
        for &idx in path.iter() {
            cursor = self.project_one(block, cursor, idx)?;
        }
        self.load_cursor(block, cursor)
    }

    fn launch<'b>(
        &self,
        block: &'b Block<'c>,
        env: &mut Env<'c, 'b, 'tcx>,
        expr: &Expr<'tcx>,
        args: &[Expr<'tcx>],
    ) -> Result<Value<'c, 'b>> {
        use reussir_backend::dialect::ty::{ifrt_array, ifrt_devices};
        use reussir_backend::melior::ir::attribute::DenseI32ArrayAttribute;
        use reussir_backend::melior::ir::operation::OperationBuilder;
        let result = self.tys.mlir_ty(expr.ty)?;
        let output = ifrt_array(self.tys.devarray_inner_of(expr.ty)?)
            .ok_or_else(|| LoweringError::feature_disabled("openxla", "kernel launch"))?;
        let control = Type::parse(self.context, "!ifrt.control")
            .ok_or_else(|| LoweringError("IFRT control type is unavailable".into()))?;
        let devices =
            ifrt_devices(output).ok_or_else(|| LoweringError("invalid launch placement".into()))?;
        let mut values = Vec::with_capacity(args.len());
        for arg in args {
            let value = self.expr(block, env, arg)?;
            if let Some(value) = value {
                self.remember_temp(env, arg, value);
            }
            values.push(value);
        }
        // Borrowed IFRT views must share the call's block, so create them only
        // after every argument is evaluated: a later argument's evaluation may
        // lower to control flow that splits the block.
        let mut operands = Vec::new();
        // Each argument's first operand: tuple arguments flatten into several.
        let mut starts = Vec::with_capacity(args.len());
        for (arg, value) in args.iter().zip(values) {
            starts.push(operands.len() as i32);
            self.launch_operand(block, value, arg.ty, &mut operands)?;
        }
        let callee = Attribute::parse(
            self.context,
            &format!("@{}::@main", super::launch::name(expr)),
        )
        .ok_or_else(|| LoweringError("invalid outlined kernel symbol".into()))?;
        let mut attrs = vec![
            (Identifier::new(self.context, "callee"), callee),
            (Identifier::new(self.context, "devices"), devices),
            (
                Identifier::new(self.context, "operandSegmentSizes"),
                DenseI32ArrayAttribute::new(self.context, &[operands.len() as i32, 0]).into(),
            ),
            (
                Identifier::new(self.context, "donated_input_indices"),
                DenseI32ArrayAttribute::new(self.context, &[]).into(),
            ),
            (
                Identifier::new(self.context, "io_aliases"),
                ArrayAttribute::new(self.context, &[]).into(),
            ),
        ];
        if let TyKind::DevArray { placement, .. } = expr.ty.kind()
            && let Some(config) = self.tys.record_of(*placement).and_then(|r| r.launch)
        {
            if let Some(level) = config.backend_optimization_level {
                attrs.push((
                    Identifier::new(self.context, "reussir.backend_optimization_level"),
                    IntegerAttribute::new(IntegerType::new(self.context, 32).into(), level as i64)
                        .into(),
                ));
            }
            if config.disable_donation {
                attrs.push((
                    Identifier::new(self.context, "reussir.disable_donation"),
                    Attribute::unit(self.context),
                ));
            }
            if config.constants != 0 {
                let inputs: Vec<i32> = config
                    .constant_positions()
                    .map(|position| starts[position as usize])
                    .collect();
                attrs.push((
                    Identifier::new(self.context, "reussir.constant_inputs"),
                    DenseI32ArrayAttribute::new(self.context, &inputs).into(),
                ));
            }
        }
        let call = OperationBuilder::new("ifrt.Call", self.loc())
            .add_operands(&operands)
            .add_results(&[output, control])
            .add_attributes(&attrs)
            .build()
            .map_err(|e| LoweringError(e.to_string().into()))?;
        let output = self.append(block, call);
        let own = OperationBuilder::new("reussir.array.from_ifrt", self.loc())
            .add_operands(&[output])
            .add_results(&[result])
            .add_attributes(&[(
                Identifier::new(self.context, "operandSegmentSizes"),
                DenseI32ArrayAttribute::new(self.context, &[1, 0, 0]).into(),
            )])
            .build()
            .map_err(|e| LoweringError(e.to_string().into()))?;
        Ok(self.append(block, own))
    }

    fn launch_operand<'b>(
        &self,
        block: &'b Block<'c>,
        value: Option<Value<'c, 'b>>,
        ty: Ty<'tcx>,
        out: &mut Vec<Value<'c, 'b>>,
    ) -> Result<()> {
        use reussir_backend::melior::ir::operation::OperationBuilder;
        match ty.kind() {
            TyKind::Unit => Ok(()),
            TyKind::Tuple(fields) => {
                let value = value
                    .ok_or_else(|| LoweringError("tuple launch operand has no value".into()))?;
                for (index, &field) in fields.iter().enumerate() {
                    if is_unit(field) {
                        continue;
                    }
                    let cursor =
                        self.project_one(block, Cursor::Value { val: value, ty }, index as u32)?;
                    let field_value = self.load_cursor(block, cursor)?;
                    self.launch_operand(block, Some(field_value), field, out)?;
                }
                Ok(())
            }
            TyKind::DevArray { .. } => {
                let value = value
                    .ok_or_else(|| LoweringError("device launch operand has no value".into()))?;
                let view =
                    reussir_backend::dialect::ty::ifrt_array(self.tys.devarray_inner_of(ty)?)
                        .ok_or_else(|| {
                            LoweringError::feature_disabled("openxla", "kernel launch")
                        })?;
                let op = OperationBuilder::new("reussir.array.to_ifrt", self.loc())
                    .add_operands(&[value])
                    .add_results(&[view])
                    .build()
                    .map_err(|e| LoweringError(e.to_string().into()))?;
                out.push(self.append(block, op));
                Ok(())
            }
            _ => err("launch operands must be DevArray buffers, tuples of buffers, or unit"),
        }
    }

    /// Advance the projection [`Cursor`] by one field index.
    fn project_one<'b>(
        &self,
        block: &'b Block<'c>,
        cursor: Cursor<'c, 'b, 'tcx>,
        idx: u32,
    ) -> Result<Cursor<'c, 'b, 'tcx>> {
        let loc = self.loc();
        match cursor {
            Cursor::Value { val, ty } => {
                if let Some(cap) = self.record_ref_cap(ty)? {
                    // A boxed record value (shared or regional) is an rc pointer:
                    // borrow it at its capability to obtain a reference, then
                    // project through that reference. An arc'd box opens the
                    // atomic context its interior inherits.
                    let inner = self.tys.record_inner_of(ty)?;
                    let atomic = matches!(ty.kind(), TyKind::Arc(_));
                    let ref_ty = self.tys.borrow_ref_type(ty, inner, cap);
                    let borrowed = self.append(
                        block,
                        dialect::rc_borrow(self.context, ref_ty, val, loc).into(),
                    );
                    self.project_ref(block, borrowed, ty, cap, atomic, idx)
                } else {
                    // An inline `[value]` record value: read the field out by value
                    // (an inline record has no `[field]` link members).
                    let (field_ty, _) = self.field_at(ty, idx)?;
                    let field_mlir = self.tys.storage_ty(field_ty)?;
                    let extracted = self.append(
                        block,
                        builders::record_extract(self.context, val, idx as usize, field_mlir, loc),
                    );
                    Ok(Cursor::Value {
                        val: extracted,
                        ty: field_ty,
                    })
                }
            }
            Cursor::Ref {
                val,
                ty,
                cap,
                atomic,
            } => self.project_ref(block, val, ty, cap, atomic, idx),
        }
    }

    /// Project field `idx` out of a reference (`ref<record_ty, ref_cap>`) into a
    /// record. A field stored as a pointer link — a `[shared]`/`[regional]`
    /// record member — is loaded to its `rc` value, ready to be re-borrowed or
    /// returned; an inline field stays a reference until the walk finishes.
    fn project_ref<'b>(
        &self,
        block: &'b Block<'c>,
        reference: Value<'c, 'b>,
        record_ty: Ty<'tcx>,
        ref_cap: ReussirCapability,
        ref_atomic: bool,
        idx: u32,
    ) -> Result<Cursor<'c, 'b, 'tcx>> {
        let loc = self.loc();
        let proj = self.projected_member(record_ty, ref_cap, ref_atomic, idx)?;
        let proj_ref_ty = self
            .tys
            .ref_type_in(proj.elem_ty, proj.proj_cap, proj.atomic);
        let index = IntegerAttribute::new(Type::index(self.context), i64::from(idx));
        let projected = self.append(
            block,
            dialect::ref_project(self.context, proj_ref_ty, reference, index, loc).into(),
        );
        if proj.is_link {
            let loaded = self.append(
                block,
                dialect::ref_load(self.context, proj.elem_ty, projected, loc).into(),
            );
            Ok(Cursor::Value {
                val: loaded,
                ty: proj.field_ty,
            })
        } else {
            Ok(Cursor::Ref {
                val: projected,
                ty: proj.field_ty,
                cap: proj.proj_cap,
                atomic: proj.atomic,
            })
        }
    }

    /// The capability to borrow a record-typed value at, or `None` for an inline
    /// `[value]` record (or a non-record type) that is held by value rather than
    /// behind an `rc` pointer.
    fn record_ref_cap(&self, ty: Ty<'tcx>) -> Result<Option<ReussirCapability>> {
        if self.tys.is_shared_record(ty) {
            Ok(Some(ReussirCapability::Shared))
        } else if self.tys.is_regional_record(ty) {
            Ok(Some(regional_capability(ty)?))
        } else {
            Ok(None)
        }
    }

    /// How field `idx` of `record_ty` projects out of a `ref<…, ref_cap>`: its
    /// MIR type, the projected reference's element type and capability, and
    /// whether that projection is a pointer link to load (an `rc` member) or an
    /// inline sub-field to keep navigating by reference.
    ///
    /// This mirrors the dialect's member-projection rule: a `[shared]` record
    /// member projects to an `rc` link; anything else projects to its own type,
    /// inline. The projected reference inherits the parent reference's capability.
    fn projected_member(
        &self,
        record_ty: Ty<'tcx>,
        ref_cap: ReussirCapability,
        ref_atomic: bool,
        idx: u32,
    ) -> Result<ProjectedMember<'c, 'tcx>> {
        let (field_ty, is_field) = self.field_at(record_ty, idx)?;
        self.projected_member_of(field_ty, is_field, ref_cap, ref_atomic)
    }

    /// The projection of a member given its MIR type and link flag directly, the
    /// core of [`projected_member`](Self::projected_member). Split out so a
    /// variant case payload — which has no MIR record [`Ty`] to look a layout up
    /// in, only a [`VariantDef`](mir::VariantDef) field list — can project its
    /// fields the same way (a case field is never a `[field]` link).
    fn projected_member_of(
        &self,
        field_ty: Ty<'tcx>,
        is_field: bool,
        ref_cap: ReussirCapability,
        ref_atomic: bool,
    ) -> Result<ProjectedMember<'c, 'tcx>> {
        if is_field {
            // A mutable link: `nullable<rc<inner, flex|rigid>>`. Taken out of a
            // `flex` parent the slot is itself writable (`field` capability); out
            // of a `rigid` (frozen) parent it is read-only. The MIR types the
            // member `Nullable<Record>`, so name the link's element record.
            let inner = self.tys.record_inner_of(field_link_element(field_ty))?;
            let link_cap = if ref_cap == ReussirCapability::Flex {
                ReussirCapability::Flex
            } else {
                ReussirCapability::Rigid
            };
            let elem_ty = self
                .tys
                .nullable_type(self.tys.rc_type_with_cap(inner, link_cap));
            let proj_cap = if ref_cap == ReussirCapability::Flex {
                ReussirCapability::Field
            } else {
                ref_cap
            };
            Ok(ProjectedMember {
                field_ty,
                elem_ty,
                proj_cap,
                is_link: true,
                atomic: ref_atomic,
            })
        } else if matches!(field_ty.kind(), TyKind::Arc(_)) && field_ty.bigint().is_none() {
            // An explicit `Arc` member: the link's atomicity is *written* (the
            // container cannot derive it — an atomic island in normal space).
            Ok(ProjectedMember {
                field_ty,
                elem_ty: self.tys.storage_ty(field_ty)?,
                proj_cap: ref_cap,
                is_link: true,
                atomic: ref_atomic,
            })
        } else if self.tys.is_shared_record(field_ty) {
            // A bare shared member: the link derives from the parent context
            // (whole-subtree rule) — one declaration serves both colorings of
            // a recursive spine, so under an atomic parent the loaded value is
            // refined to its `Arc` coloring, mirroring the regional member's
            // rigid refinement below.
            let inner = self.tys.record_inner_of(field_ty)?;
            let field_ty = if ref_atomic {
                self.tcx.mk_arc(field_ty)
            } else {
                field_ty
            };
            Ok(ProjectedMember {
                field_ty,
                elem_ty: self.tys.rc_type_in(inner, ref_atomic),
                proj_cap: ref_cap,
                is_link: true,
                atomic: ref_atomic,
            })
        } else if self.tys.is_regional_record(field_ty) {
            // A non-`[field]` regional member is a frozen link: the dialect
            // projects it to `rc<inner, rigid>` unconditionally
            // (`getProjectedType`, lib/IR/ReussirTypes.cpp) — exactly the
            // shared-member shape, at `rigid` capability. The record *layout*
            // keeps the member's unrefined `Regional` coloring, so refine the
            // loaded cursor's type to `Rigid` here, matching the coloring
            // elaboration gives the projection expression itself.
            let TyKind::Record { def, args, .. } = *field_ty.kind() else {
                return err("regional member is not a record type");
            };
            let rigid_ty = self.tcx.mk_record(def, args, Flexivity::Rigid);
            let inner = self.tys.record_inner_of(field_ty)?;
            Ok(ProjectedMember {
                field_ty: rigid_ty,
                elem_ty: self.tys.rc_type_with_cap(inner, ReussirCapability::Rigid),
                proj_cap: ref_cap,
                is_link: true,
                atomic: ref_atomic,
            })
        } else if matches!(
            field_ty.kind(),
            TyKind::Cell { .. } | TyKind::DevArray { .. }
        ) {
            // A cell member is stored as a bare payload type in the record
            // declaration, but dialect projection materializes a shared rc link
            // whose atomicity the cell kind itself decides.
            Ok(ProjectedMember {
                field_ty,
                elem_ty: self.tys.storage_ty(field_ty)?,
                proj_cap: ref_cap,
                is_link: true,
                atomic: ref_atomic,
            })
        } else if let TyKind::Nullable(elem) = *field_ty.kind()
            && ref_atomic
            && self.tys.is_shared_record(elem)
            && !matches!(elem.kind(), TyKind::Arc(_))
        {
            // A nullable-wrapped bare shared link under an atomic parent: the
            // whole-subtree rule floods through the wrapper — refine both the
            // slot type and the loaded value's coloring.
            let field_ty = self.tcx.mk_nullable(self.tcx.mk_arc(elem));
            Ok(ProjectedMember {
                field_ty,
                elem_ty: self.tys.storage_ty(field_ty)?,
                proj_cap: ref_cap,
                is_link: false,
                atomic: ref_atomic,
            })
        } else {
            Ok(ProjectedMember {
                field_ty,
                elem_ty: self.tys.storage_ty(field_ty)?,
                proj_cap: ref_cap,
                is_link: false,
                atomic: ref_atomic,
            })
        }
    }

    /// The MIR type of field `idx` of a compound record, and whether it is a
    /// mutable `[field]` link.
    fn field_at(&self, record_ty: Ty<'tcx>, idx: u32) -> Result<(Ty<'tcx>, bool)> {
        if let TyKind::Tuple(fields) = record_ty.kind() {
            return fields
                .get(idx as usize)
                .copied()
                .map(|ty| (ty, false))
                .ok_or_else(|| {
                    LoweringError(format!("tuple field index {idx} out of range").into())
                });
        }
        let rec = self
            .tys
            .record_of(record_ty)
            .ok_or_else(|| LoweringError("projection base is not a record".into()))?;
        let members = match rec.layout {
            mir::RecordLayout::Compound(_, ms) => ms,
            mir::RecordLayout::Variant(_) => return err("projection of an enum value"),
            mir::RecordLayout::Opaque { .. } => {
                return err("projection of an opaque `#[ffi]` value");
            }
        };
        let field = members
            .get(idx as usize)
            .ok_or_else(|| LoweringError(format!("field index {idx} out of range").into()))?;
        Ok((field.ty, field.is_field))
    }

    /// Materialize a [`Cursor`] as a loaded SSA value, loading through a trailing
    /// reference if the walk ended on one.
    fn load_cursor<'b>(
        &self,
        block: &'b Block<'c>,
        cursor: Cursor<'c, 'b, 'tcx>,
    ) -> Result<Value<'c, 'b>> {
        match cursor {
            Cursor::Value { val, .. } => Ok(val),
            Cursor::Ref { val, ty, .. } => {
                let inner = self.tys.storage_ty(ty)?;
                Ok(self.append(
                    block,
                    dialect::ref_load(self.context, inner, val, self.loc()).into(),
                ))
            }
        }
    }

    /// Append `op` to `block` and return its single result as a value.
    fn append<'b>(&self, block: &'b Block<'c>, op: Operation<'c>) -> Value<'c, 'b> {
        block.append_operation(op).result(0).unwrap().into()
    }

    // --- Reference-count op emission ----------------------------------------

    /// Emit the reference-count ops the ownership analysis placed *before* node
    /// `id`. A `dup`/`drop` targets a named local; a `dup-value`/`drop-value`
    /// targets a live temporary held in [`Env::temps`] — the `match` scrutinee
    /// whose per-arm settlement (its drop, placed before each leaf body) is keyed
    /// to the temporary's own id rather than to a variable.
    fn emit_rc_before<'b>(
        &self,
        block: &'b Block<'c>,
        env: &Env<'c, 'b, 'tcx>,
        id: ExprId,
    ) -> Result<()> {
        let ops = self.ownership.borrow().before(id).to_vec();
        for op in ops {
            match op {
                RcOp::Dup(v) => self.emit_inc_var(block, env, v)?,
                RcOp::Drop(v) => self.emit_dec_var(block, env, v)?,
                RcOp::DupValue(target) => self.emit_inc_temp(block, env, target)?,
                RcOp::DropValue(target) => self.emit_dec_temp(block, env, target)?,
            }
        }
        Ok(())
    }

    /// Emit the reference-count ops the ownership analysis placed *after* node
    /// `id`, whose `ty`/`value` are the node's just-produced result. A `DupValue`/
    /// `DropValue` keyed by `id` acts on that result (a borrowed field to retain,
    /// or a discarded result to release).
    fn emit_rc_after<'b>(
        &self,
        block: &'b Block<'c>,
        env: &Env<'c, 'b, 'tcx>,
        id: ExprId,
        ty: Ty<'tcx>,
        value: Option<Value<'c, 'b>>,
    ) -> Result<()> {
        let ops = self.ownership.borrow().after(id).to_vec();
        for op in ops {
            match op {
                RcOp::Dup(v) => self.emit_inc_var(block, env, v)?,
                RcOp::Drop(v) => self.emit_dec_var(block, env, v)?,
                RcOp::DupValue(target) if target == id => {
                    let val = value
                        .ok_or_else(|| LoweringError("retain of a node with no value".into()))?;
                    self.emit_inc(block, val, ty)?;
                }
                RcOp::DropValue(target) if target == id => {
                    let val = value
                        .ok_or_else(|| LoweringError("release of a node with no value".into()))?;
                    self.emit_dec(block, val, ty)?;
                }
                RcOp::DupValue(target) => self.emit_inc_temp(block, env, target)?,
                RcOp::DropValue(target) => self.emit_dec_temp(block, env, target)?,
            }
        }
        Ok(())
    }

    /// Record a temporary's value and type under its [`ExprId`] so a value-keyed
    /// reference-count op the ownership pass anchored to a *later* node can find
    /// it. A deferred `DropValue`/`DupValue` (the `match` scrutinee's per-arm
    /// drop, or a projection base freed after the field is borrowed out) fires
    /// in [`emit_rc_after`](Self::emit_rc_after) of the node it is keyed to, not
    /// of the temporary itself, so the value must outlive its own lowering; this
    /// stashes it. Entries live for the rest of the (sub)scope — the ids are
    /// unique, so a stale entry is never mislooked-up, and subscope truncation
    /// reclaims them.
    fn remember_temp<'b>(&self, env: &mut Env<'c, 'b, 'tcx>, e: &Expr<'tcx>, val: Value<'c, 'b>) {
        self.temp_tys.borrow_mut().insert(e.id, e.ty);
        env.temps.insert(e.id, val);
    }

    /// Increment the refcount of the temporary held in [`Env::temps`] under `id`
    /// (see [`emit_rc_before`](Self::emit_rc_before)); an unknown id is a genuine
    /// gap — a value op keyed to a temporary the walk did not record.
    fn emit_inc_temp<'b>(
        &self,
        block: &'b Block<'c>,
        env: &Env<'c, 'b, 'tcx>,
        id: ExprId,
    ) -> Result<()> {
        match (env.temps.get(&id).copied(), self.temp_ty(id)) {
            (Some(val), Some(ty)) => self.emit_inc(block, val, ty),
            _ => err("reference-count op on an unbound temporary is not supported"),
        }
    }

    /// Decrement the refcount of the temporary held in [`Env::temps`] under `id`
    /// (the dual of [`emit_inc_temp`](Self::emit_inc_temp)).
    fn emit_dec_temp<'b>(
        &self,
        block: &'b Block<'c>,
        env: &Env<'c, 'b, 'tcx>,
        id: ExprId,
    ) -> Result<()> {
        match (env.temps.get(&id).copied(), self.temp_ty(id)) {
            (Some(val), Some(ty)) => self.emit_dec(block, val, ty),
            _ => err("reference-count op on an unbound temporary is not supported"),
        }
    }

    /// Increment the refcount owned by local `v`. A value-less local (e.g. unit)
    /// holds no resource, so there is nothing to do.
    fn emit_inc_var<'b>(
        &self,
        block: &'b Block<'c>,
        env: &Env<'c, 'b, 'tcx>,
        v: VarId,
    ) -> Result<()> {
        match (env.vars.get(&v).copied(), self.var_ty(v)) {
            (Some(val), Some(ty)) => self.emit_inc(block, val, ty),
            _ => Ok(()),
        }
    }

    /// Decrement the refcount owned by local `v` (see [`emit_inc_var`](Self::emit_inc_var)).
    fn emit_dec_var<'b>(
        &self,
        block: &'b Block<'c>,
        env: &Env<'c, 'b, 'tcx>,
        v: VarId,
    ) -> Result<()> {
        match (env.vars.get(&v).copied(), self.var_ty(v)) {
            (Some(val), Some(ty)) => self.emit_dec(block, val, ty),
            _ => Ok(()),
        }
    }

    /// Increment a value's refcount: an `rc` pointer is incremented directly,
    /// while an inline record that transitively owns rc fields is acquired through
    /// a reference (which increments every rc pointer it reaches).
    fn emit_inc<'b>(&self, block: &'b Block<'c>, val: Value<'c, 'b>, ty: Ty<'tcx>) -> Result<()> {
        let loc = self.loc();
        if ty.bigint().is_some() {
            block.append_operation(rcgmp::retain(val, loc));
            return Ok(());
        }
        // A managed `rc` pointer — a shared record, a rigid regional record, or a
        // closure — is bumped directly; an inline `[value]` record is acquired
        // through a reference (which reaches the rc pointers inside it).
        if self.tys.is_managed_rc(ty) {
            block.append_operation(dialect::rc_inc(self.context, val, loc).into());
            Ok(())
        } else if matches!(ty.kind(), TyKind::Record { .. } | TyKind::Tuple(_)) {
            let reference = self.spill(block, val, ty)?;
            block.append_operation(dialect::ref_acquire(self.context, reference, loc).into());
            Ok(())
        } else if let TyKind::Nullable(inner) = *ty.kind() {
            self.emit_rc_nullable(block, val, inner, true)
        } else {
            err("reference-count increment on an unsupported type")
        }
    }

    fn cleanup_attr(&self, ty: Ty<'tcx>) -> Option<ArrayAttribute<'c>> {
        let hooks = self.tys.cleanup_hooks(ty);
        if hooks.is_empty() {
            return None;
        }
        let hooks: Vec<Attribute<'c>> = hooks
            .iter()
            .copied()
            .map(|hook| FlatSymbolRefAttribute::new(self.context, self.program.symbol(hook)).into())
            .collect();
        Some(ArrayAttribute::new(self.context, &hooks))
    }

    fn build_rc_dec(
        &self,
        value: Value<'c, '_>,
        ty: Ty<'tcx>,
        location: Location<'c>,
    ) -> Operation<'c> {
        let mut builder =
            dialect::ReussirRcDecOperation::builder(self.context, location).rc_ptr(value);
        if let Some(cleanup) = self.cleanup_attr(ty) {
            builder = builder.cleanup(cleanup);
        }
        builder.build().into()
    }

    fn build_ref_drop(
        &self,
        reference: Value<'c, '_>,
        ty: Ty<'tcx>,
        location: Location<'c>,
    ) -> Operation<'c> {
        let mut builder =
            dialect::ReussirRefDropOperation::builder(self.context, location).r#ref(reference);
        if let Some(cleanup) = self.cleanup_attr(ty) {
            builder = builder.cleanup(cleanup);
        }
        builder.build().into()
    }

    /// Decrement a value's refcount, the dual of [`emit_inc`](Self::emit_inc): an
    /// `rc` pointer is decremented directly, an inline record is dropped through a
    /// reference (releasing every rc pointer it reaches).
    fn emit_dec<'b>(&self, block: &'b Block<'c>, val: Value<'c, 'b>, ty: Ty<'tcx>) -> Result<()> {
        let loc = self.loc();
        if ty.bigint().is_some() {
            block.append_operation(rcgmp::release(val, loc));
            return Ok(());
        }
        // The dual of [`emit_inc`](Self::emit_inc): a managed `rc` pointer (shared
        // record, rigid regional record, or closure) is decremented directly, an
        // inline `[value]` record dropped through a reference.
        if self.tys.is_managed_rc(ty) {
            block.append_operation(self.build_rc_dec(val, ty, loc));
            Ok(())
        } else if matches!(ty.kind(), TyKind::Record { .. } | TyKind::Tuple(_)) {
            let reference = self.spill(block, val, ty)?;
            block.append_operation(self.build_ref_drop(reference, ty, loc));
            Ok(())
        } else if let TyKind::Nullable(inner) = *ty.kind() {
            self.emit_rc_nullable(block, val, inner, false)
        } else {
            err("reference-count decrement on an unsupported type")
        }
    }

    /// Null-guarded refcount op on a `Nullable<inner>` value: `rc.inc`/`rc.dec`
    /// reject a nullable operand and do not null-check, so the pointer is
    /// checked, unwrapped (`nullable.coerce`), and counted only when non-null —
    /// a null link is a no-op, never a deallocation (issue 213).
    fn emit_rc_nullable<'b>(
        &self,
        block: &'b Block<'c>,
        val: Value<'c, 'b>,
        inner: Ty<'tcx>,
        inc: bool,
    ) -> Result<()> {
        let loc = self.loc();
        let i1 = IntegerType::new(self.context, 1).into();
        let flag = self.append(
            block,
            dialect::nullable_check(self.context, i1, val, loc).into(),
        );
        let then_block = Block::new(&[]);
        let inner_mlir = self.tys.mlir_ty(inner)?;
        let unwrapped = self.append(
            &then_block,
            dialect::nullable_coerce(self.context, inner_mlir, val, loc).into(),
        );
        if inc {
            self.emit_inc(&then_block, unwrapped, inner)?;
        } else {
            self.emit_dec(&then_block, unwrapped, inner)?;
        }
        then_block.append_operation(scf::r#yield(&[], loc));
        let then_region = Region::new();
        then_region.append_block(then_block);
        let else_block = Block::new(&[]);
        else_block.append_operation(scf::r#yield(&[], loc));
        let else_region = Region::new();
        else_region.append_block(else_block);
        block.append_operation(scf::r#if(flag, &[], then_region, else_region, loc));
        Ok(())
    }

    /// Spill a value to a fresh stack slot and return an (unspecified-capability)
    /// reference to it, so the recursive acquire/drop ops can walk its fields.
    fn spill<'b>(
        &self,
        block: &'b Block<'c>,
        val: Value<'c, 'b>,
        ty: Ty<'tcx>,
    ) -> Result<Value<'c, 'b>> {
        let inner = self.tys.mlir_ty(ty)?;
        let ref_ty = self.tys.unspecified_ref_type(inner);
        Ok(self.append(
            block,
            dialect::ref_spilled(self.context, ref_ty, val, self.loc()).into(),
        ))
    }

    fn negate<'b>(
        &self,
        block: &'b Block<'c>,
        env: &mut Env<'c, 'b, 'tcx>,
        x: &Expr<'tcx>,
    ) -> Result<Value<'c, 'b>> {
        let loc = self.loc();
        let xv = self
            .expr(block, env, x)?
            .ok_or_else(|| LoweringError("negate on unit".into()))?;
        match x.ty.kind() {
            TyKind::Fp(_) => Ok(self.append(block, arith::negf(xv, loc))),
            TyKind::Int(_) => {
                let ty = self.tys.mlir_ty(x.ty)?;
                let zero = self.append(
                    block,
                    arith::constant(self.context, IntegerAttribute::new(ty, 0).into(), loc),
                );
                Ok(self.append(block, arith::subi(zero, xv, loc)))
            }
            // Monomorphization rejects negating a `Nat`.
            _ if x.ty.bigint().is_some() => {
                Ok(self.append(block, rcgmp::unary(rcgmp::Unary::Neg, xv, loc)))
            }
            _ => err("negate on non-numeric type"),
        }
    }

    fn not<'b>(
        &self,
        block: &'b Block<'c>,
        env: &mut Env<'c, 'b, 'tcx>,
        x: &Expr<'tcx>,
    ) -> Result<Value<'c, 'b>> {
        let loc = self.loc();
        let xv = self
            .expr(block, env, x)?
            .ok_or_else(|| LoweringError("not on unit".into()))?;
        let i1 = IntegerType::new(self.context, 1).into();
        let one = self.append(
            block,
            arith::constant(self.context, IntegerAttribute::new(i1, 1).into(), loc),
        );
        Ok(self.append(block, arith::xori(xv, one, loc)))
    }

    fn arith<'b>(
        &self,
        block: &'b Block<'c>,
        env: &mut Env<'c, 'b, 'tcx>,
        l: &Expr<'tcx>,
        op: ArithOp,
        r: &Expr<'tcx>,
        ty: Ty<'tcx>,
    ) -> Result<Value<'c, 'b>> {
        let loc = self.loc();
        let lv = self
            .expr(block, env, l)?
            .ok_or_else(|| LoweringError("arith operand is unit".into()))?;
        let rv = self
            .expr(block, env, r)?
            .ok_or_else(|| LoweringError("arith operand is unit".into()))?;
        if let Some((int, _)) = ty.bigint() {
            return self.bigint_arith(block, int, op, lv, rv);
        }
        let signed = matches!(ty.kind(), TyKind::Int(IntTy::Signed(_)));
        let float = matches!(ty.kind(), TyKind::Fp(_));
        let op = match (op, float, signed) {
            (ArithOp::Add, false, _) => arith::addi(lv, rv, loc),
            (ArithOp::Add, true, _) => arith::addf(lv, rv, loc),
            (ArithOp::Sub, false, _) => arith::subi(lv, rv, loc),
            (ArithOp::Sub, true, _) => arith::subf(lv, rv, loc),
            (ArithOp::Mul, false, _) => arith::muli(lv, rv, loc),
            (ArithOp::Mul, true, _) => arith::mulf(lv, rv, loc),
            (ArithOp::Div, true, _) => arith::divf(lv, rv, loc),
            (ArithOp::Div, false, true) => arith::divsi(lv, rv, loc),
            (ArithOp::Div, false, false) => arith::divui(lv, rv, loc),
            (ArithOp::Mod, true, _) => arith::remf(lv, rv, loc),
            (ArithOp::Mod, false, true) => arith::remsi(lv, rv, loc),
            (ArithOp::Mod, false, false) => arith::remui(lv, rv, loc),
            (ArithOp::And, ..) => arith::andi(lv, rv, loc),
            (ArithOp::Or, ..) => arith::ori(lv, rv, loc),
            // Bitwise: the checker admits only `Integral` operands, so the
            // float flag is always false here. The shift amount shares the
            // operand type; a right shift follows the operand's signedness
            // (arithmetic for signed, logical for unsigned).
            (ArithOp::BitAnd, ..) => arith::andi(lv, rv, loc),
            (ArithOp::BitOr, ..) => arith::ori(lv, rv, loc),
            (ArithOp::BitXor, ..) => arith::xori(lv, rv, loc),
            (ArithOp::Shl, ..) => arith::shli(lv, rv, loc),
            (ArithOp::Shr, _, true) => arith::shrsi(lv, rv, loc),
            (ArithOp::Shr, _, false) => arith::shrui(lv, rv, loc),
        };
        Ok(self.append(block, op))
    }

    fn cmp<'b>(
        &self,
        block: &'b Block<'c>,
        env: &mut Env<'c, 'b, 'tcx>,
        l: &Expr<'tcx>,
        op: CmpOp,
        r: &Expr<'tcx>,
    ) -> Result<Value<'c, 'b>> {
        let loc = self.loc();
        let operand_ty = l.ty;
        let lv = self
            .expr(block, env, l)?
            .ok_or_else(|| LoweringError("cmp operand is unit".into()))?;
        let rv = self
            .expr(block, env, r)?
            .ok_or_else(|| LoweringError("cmp operand is unit".into()))?;
        if operand_ty.bigint().is_some() {
            return Ok(self.bigint_cmp(block, env, l, lv, op, r, rv));
        }
        // Strings compare through the dedicated ops: `==`/`!=` via byte
        // equality, orderings via the memcmp-convention three-way compare
        // against zero. This also serves `Ord::cmp` — the synthesized
        // three-way function is built over these same comparisons.
        if matches!(operand_ty.kind(), TyKind::Str) {
            let op = match op {
                CmpOp::Eq => builders::str_equal(self.context, lv, rv, loc),
                CmpOp::Ne => {
                    let eq = self.append(block, builders::str_equal(self.context, lv, rv, loc));
                    let i1_ty = IntegerType::new(self.context, 1).into();
                    let one = self.append(
                        block,
                        arith::constant(self.context, IntegerAttribute::new(i1_ty, 1).into(), loc),
                    );
                    arith::xori(eq, one, loc)
                }
                ordering => {
                    let order =
                        self.append(block, builders::str_compare(self.context, lv, rv, loc));
                    let i32_ty = IntegerType::new(self.context, 32).into();
                    let zero = self.append(
                        block,
                        arith::constant(self.context, IntegerAttribute::new(i32_ty, 0).into(), loc),
                    );
                    let pred = match ordering {
                        CmpOp::Lt => CmpiPredicate::Slt,
                        CmpOp::Le => CmpiPredicate::Sle,
                        CmpOp::Gt => CmpiPredicate::Sgt,
                        CmpOp::Ge => CmpiPredicate::Sge,
                        CmpOp::Eq | CmpOp::Ne => unreachable!("handled above"),
                    };
                    arith::cmpi(self.context, pred, order, zero, loc)
                }
            };
            return Ok(self.append(block, op));
        }
        let signed = matches!(operand_ty.kind(), TyKind::Int(IntTy::Signed(_)));
        let float = matches!(operand_ty.kind(), TyKind::Fp(_));
        let op = if float {
            // Ordered relational/equality predicates (NaN operand ⇒ false),
            // except `!=`, which is unordered so that `NaN != x` is true — the
            // usual IEEE/C semantics, matching how `==`/`!=` lower elsewhere.
            let pred = match op {
                CmpOp::Lt => CmpfPredicate::Olt,
                CmpOp::Gt => CmpfPredicate::Ogt,
                CmpOp::Le => CmpfPredicate::Ole,
                CmpOp::Ge => CmpfPredicate::Oge,
                CmpOp::Eq => CmpfPredicate::Oeq,
                CmpOp::Ne => CmpfPredicate::Une,
            };
            arith::cmpf(self.context, pred, lv, rv, loc)
        } else {
            let pred = match (op, signed) {
                (CmpOp::Eq, _) => CmpiPredicate::Eq,
                (CmpOp::Ne, _) => CmpiPredicate::Ne,
                (CmpOp::Lt, true) => CmpiPredicate::Slt,
                (CmpOp::Le, true) => CmpiPredicate::Sle,
                (CmpOp::Gt, true) => CmpiPredicate::Sgt,
                (CmpOp::Ge, true) => CmpiPredicate::Sge,
                (CmpOp::Lt, false) => CmpiPredicate::Ult,
                (CmpOp::Le, false) => CmpiPredicate::Ule,
                (CmpOp::Gt, false) => CmpiPredicate::Ugt,
                (CmpOp::Ge, false) => CmpiPredicate::Uge,
            };
            arith::cmpi(self.context, pred, lv, rv, loc)
        };
        Ok(self.append(block, op))
    }

    fn cast<'b>(
        &self,
        block: &'b Block<'c>,
        env: &mut Env<'c, 'b, 'tcx>,
        x: &Expr<'tcx>,
        to: Ty<'tcx>,
    ) -> Result<Option<Value<'c, 'b>>> {
        let loc = self.loc();
        let xv = self
            .expr(block, env, x)?
            .ok_or_else(|| LoweringError("cast operand is unit".into()))?;
        if x.ty.bigint().is_some() || to.bigint().is_some() {
            return self.bigint_cast(block, env, x, xv, to).map(Some);
        }
        let src = num_class(x.ty)?;
        let dst = num_class(to)?;
        let to_ty = self.tys.mlir_ty(to)?;
        let op = match (src.float, dst.float) {
            (false, false) => {
                if dst.width == src.width {
                    return Ok(Some(xv)); // same integer width, no-op
                } else if dst.width < src.width {
                    arith::trunci(xv, to_ty, loc)
                } else if src.signed {
                    arith::extsi(xv, to_ty, loc)
                } else {
                    arith::extui(xv, to_ty, loc)
                }
            }
            (false, true) => {
                if src.signed {
                    arith::sitofp(xv, to_ty, loc)
                } else {
                    arith::uitofp(xv, to_ty, loc)
                }
            }
            (true, false) => {
                if dst.signed {
                    arith::fptosi(xv, to_ty, loc)
                } else {
                    arith::fptoui(xv, to_ty, loc)
                }
            }
            (true, true) => {
                if dst.width == src.width {
                    return Ok(Some(xv));
                } else if dst.width < src.width {
                    builders::truncf(xv, to_ty, loc)
                } else {
                    arith::extf(xv, to_ty, loc)
                }
            }
        };
        Ok(Some(self.append(block, op)))
    }

    fn lower_while<'b>(
        &self,
        block: &'b Block<'c>,
        env: &mut Env<'c, 'b, 'tcx>,
        state: VarId,
        initial: &Expr<'tcx>,
        condition: &Expr<'tcx>,
        body: &Expr<'tcx>,
    ) -> Result<Option<Value<'c, 'b>>> {
        use reussir_backend::melior::ir::operation::OperationBuilder;
        let loc = self.loc();
        let initial_value = self.expr(block, env, initial)?;
        let types = if is_unit(initial.ty) {
            vec![]
        } else {
            vec![self.tys.mlir_ty(initial.ty)?]
        };
        let operands: Vec<_> = initial_value.into_iter().collect();
        self.bind_var_ty(state, initial.ty);
        let before = Block::new(&types.iter().map(|&t| (t, loc)).collect::<Vec<_>>());
        env.subscope(|scope| {
            let args: Vec<Value<'c, '_>> = (0..types.len())
                .map(|i| before.argument(i).unwrap().into())
                .collect();
            if let Some(&value) = args.first() {
                scope.vars.insert(state, value);
            }
            // Each terminator has the span of its expression, not the span of
            // the loop. This keeps the source span of each region correct.
            let condition_loc = self.location(condition.span);
            let condition = self
                .expr(&before, scope, condition)?
                .ok_or_else(|| LoweringError("while condition produced no value".into()))?;
            let mut operands = vec![condition];
            operands.extend(args);
            before.append_operation(
                OperationBuilder::new("scf.condition", condition_loc)
                    .add_operands(&operands)
                    .build()
                    .map_err(|e| LoweringError(e.to_string().into()))?,
            );
            Ok::<_, LoweringError>(())
        })?;
        let after = Block::new(&types.iter().map(|&t| (t, loc)).collect::<Vec<_>>());
        env.subscope(|scope| {
            if !types.is_empty() {
                scope.vars.insert(state, after.argument(0).unwrap().into());
            }
            let next = self.expr(&after, scope, body)?;
            after.append_operation(scf::r#yield(
                &next.into_iter().collect::<Vec<_>>(),
                self.location(body.span),
            ));
            Ok::<_, LoweringError>(())
        })?;
        let before_region = Region::new();
        before_region.append_block(before);
        let after_region = Region::new();
        after_region.append_block(after);
        let op = block.append_operation(
            OperationBuilder::new("scf.while", loc)
                .add_operands(&operands)
                .add_results(&types)
                .add_regions([before_region, after_region])
                .build()
                .map_err(|e| LoweringError(e.to_string().into()))?,
        );
        Ok(if types.is_empty() {
            None
        } else {
            Some(op.result(0).unwrap().into())
        })
    }

    fn lower_if<'b>(
        &self,
        block: &'b Block<'c>,
        env: &mut Env<'c, 'b, 'tcx>,
        c: &Expr<'tcx>,
        t: &Expr<'tcx>,
        f: &Expr<'tcx>,
        ty: Ty<'tcx>,
    ) -> Result<Option<Value<'c, 'b>>> {
        let loc = self.loc();
        let cv = self
            .expr(block, env, c)?
            .ok_or_else(|| LoweringError("if condition is unit".into()))?;
        let result_tys = if is_unit(ty) {
            Vec::new()
        } else {
            vec![self.tys.mlir_ty(ty)?]
        };
        let then_region = self.branch_region(env, t, ty)?;
        let else_region = self.branch_region(env, f, ty)?;
        let op = block.append_operation(scf::r#if(cv, &result_tys, then_region, else_region, loc));
        if is_unit(ty) {
            Ok(None)
        } else {
            Ok(Some(op.result(0).unwrap().into()))
        }
    }

    /// Build one `scf.if` branch region: an entry block whose body lowers `e` in
    /// a nested scope over the enclosing environment and terminates with
    /// `scf.yield` (yielding its value unless unit-typed).
    fn branch_region<'b>(
        &self,
        env: &mut Env<'c, 'b, 'tcx>,
        e: &Expr<'tcx>,
        ty: Ty<'tcx>,
    ) -> Result<Region<'c>> {
        // The yield has the location of the branch. A branch with no other op,
        // such as a variable, then keeps its source span. A branch with no
        // span keeps the location of the `if`.
        let loc = e
            .span
            .map_or_else(|| self.loc(), |span| self.location(Some(span)));
        let block = Block::new(&[]);
        // Lower the branch in a nested scope over the same environment: it sees
        // the outer locals and region, and any bindings it adds are rewound when
        // the scope returns, before the block is moved into its region below.
        env.subscope(|scope| {
            let value = self.expr(&block, scope, e)?;
            if is_unit(ty) {
                block.append_operation(scf::r#yield(&[], loc));
            } else {
                let v = value.ok_or_else(|| LoweringError("if branch produced no value".into()))?;
                block.append_operation(scf::r#yield(&[v], loc));
            }
            Ok::<_, LoweringError>(())
        })?;
        let region = Region::new();
        region.append_block(block);
        Ok(region)
    }

    // ----- built-in cell operations -----

    fn lower_cell_intrinsic<'b>(
        &self,
        block: &'b Block<'c>,
        env: &mut Env<'c, 'b, 'tcx>,
        e: &Expr<'tcx>,
        func: CellFn,
        args: &'tcx [Expr<'tcx>],
    ) -> Result<Option<Value<'c, 'b>>> {
        let loc = self.loc();
        match func {
            CellFn::Alloc => {
                let value = self
                    .expr(block, env, &args[0])?
                    .ok_or_else(|| LoweringError("cell element produced no value".into()))?;
                let result_ty = self.tys.mlir_ty(e.ty)?;
                Ok(Some(self.append(
                    block,
                    builders::cell_create(value, result_ty, loc),
                )))
            }
            CellFn::Get => {
                let base = &args[0];
                let cell = self
                    .expr(block, env, base)?
                    .ok_or_else(|| LoweringError("cell operand produced no value".into()))?;
                self.remember_temp(env, base, cell);
                let result_ty = self.tys.mlir_ty(e.ty)?;
                Ok(Some(
                    self.append(block, builders::cell_get(cell, result_ty, loc)),
                ))
            }
            CellFn::Set => {
                let base = &args[0];
                let cell = self
                    .expr(block, env, base)?
                    .ok_or_else(|| LoweringError("cell operand produced no value".into()))?;
                self.remember_temp(env, base, cell);
                let value = self
                    .expr(block, env, &args[1])?
                    .ok_or_else(|| LoweringError("cell element produced no value".into()))?;
                block.append_operation(builders::cell_set(value, cell, loc));
                Ok(None)
            }
            CellFn::InUse => {
                let base = &args[0];
                if !matches!(
                    *base.ty.kind(),
                    TyKind::Cell {
                        kind: reussir_core::semi::ty::CellKind::Exclusive,
                        ..
                    }
                ) {
                    return err("cell in_use operand is not an exclusive cell");
                }
                let cell = self
                    .expr(block, env, base)?
                    .ok_or_else(|| LoweringError("cell operand produced no value".into()))?;
                self.remember_temp(env, base, cell);
                let result_ty = self.tys.mlir_ty(e.ty)?;
                Ok(Some(self.append(
                    block,
                    builders::cell_in_use(cell, result_ty, loc),
                )))
            }
            CellFn::Rmw => {
                let base = &args[0];
                let cell = self
                    .expr(block, env, base)?
                    .ok_or_else(|| LoweringError("cell operand produced no value".into()))?;
                self.remember_temp(env, base, cell);
                let kernel = &args[1];
                let closure = self
                    .expr(block, env, kernel)?
                    .ok_or_else(|| LoweringError("cell update closure produced no value".into()))?;
                let TyKind::Cell { elem, kind } = *base.ty.kind() else {
                    return err("cell RMW operand is not a cell");
                };
                if matches!(
                    kind,
                    reussir_core::semi::ty::CellKind::Plain
                        | reussir_core::semi::ty::CellKind::Atomic
                ) {
                    return err("cell RMW is not supported on this cell kind");
                }
                let elem_ty = self.tys.mlir_ty(elem)?;
                let body = Block::new(&[(elem_ty, loc)]);
                let current = body
                    .argument(0)
                    .expect("cell RMW body takes the current element")
                    .into();
                // Preserve the updater's outer owner while eval consumes one
                // reference. Structural beta reduction removes this pair for a
                // literal closure nested in cell.rmw.
                body.append_operation(dialect::rc_inc(self.context, closure, loc).into());
                let replacement = self
                    .call_kernel(&body, closure, kernel.ty, &[current])?
                    .ok_or_else(|| LoweringError("cell update closure returned unit".into()))?;
                body.append_operation(builders::cell_yield(replacement, None, loc));
                let region = Region::new();
                region.append_block(body);
                block.append_operation(builders::cell_rmw(cell, None, region, loc));
                // The intrinsic consumes the updater closure; the in-region inc
                // paid only for the eval above.
                block.append_operation(dialect::rc_dec(self.context, closure, loc).into());
                Ok(None)
            }
            CellFn::Rdlock => {
                // A read transaction over an rwlock cell: the body receives a
                // *clone* of the element (loaded and acquired under the
                // shared read lock) and consumes it through the reader
                // closure; the reader's result leaves through the region
                // yield as the operation's result.
                let base = &args[0];
                let cell = self
                    .expr(block, env, base)?
                    .ok_or_else(|| LoweringError("cell operand produced no value".into()))?;
                self.remember_temp(env, base, cell);
                let kernel = &args[1];
                let closure = self
                    .expr(block, env, kernel)?
                    .ok_or_else(|| LoweringError("cell reader closure produced no value".into()))?;
                let TyKind::Cell { elem, .. } = *base.ty.kind() else {
                    return err("cell rdlock operand is not a cell");
                };
                let elem_ty = self.tys.mlir_ty(elem)?;
                let body = Block::new(&[(elem_ty, loc)]);
                let current = body
                    .argument(0)
                    .expect("cell rdlock body takes the cloned element")
                    .into();
                body.append_operation(dialect::rc_inc(self.context, closure, loc).into());
                let output = self.call_kernel(&body, closure, kernel.ty, &[current])?;
                body.append_operation(builders::scf_yield(output, loc));
                let region = Region::new();
                region.append_block(body);
                let result_ty = if is_unit(e.ty) {
                    None
                } else {
                    Some(self.tys.mlir_ty(e.ty)?)
                };
                let op = builders::cell_rdlock(cell, result_ty, region, loc);
                let result = if result_ty.is_some() {
                    Some(self.append(block, op))
                } else {
                    block.append_operation(op);
                    None
                };
                block.append_operation(dialect::rc_dec(self.context, closure, loc).into());
                Ok(result)
            }
        }
    }

    // ----- built-in array operations (issue #344) -----

    /// Lower an [`ArrayOp`](ExprKind::ArrayOp). The shapes:
    ///
    /// * `get` — borrow + view + a bounds-guarded `memref.load`;
    /// * `set` — a bounds-guarded `array.with_unique_view` storing the
    ///   element (the empty-yield implicit result is the updated array);
    /// * `splat` — a fresh `rc.create` over a poison payload (uniquely owned
    ///   by construction, so a plain borrow + view is a mutable view), filled
    ///   by a check-free `scf.for` nest (the loops iterate exactly the
    ///   extents);
    /// * `tabulate` — the same fresh box, each element computed by calling
    ///   the kernel closure;
    /// * `fold` — borrow + view and an `scf.for` nest threading the
    ///   accumulator through `iter_args`, the kernel closure called per
    ///   element.
    ///
    /// The kernel closure is called through the frontend's standard
    /// per-call chain — a per-iteration `rc.inc` pre-paying the consume,
    /// then `uniqify → apply… → eval` — which is exactly the loop-carried
    /// redex the closure beta reduction inlines at `-Oaggressive`: a literal
    /// lambda kernel fuses into the nest, leaving check-free loops with no
    /// closure calls and no per-iteration rc traffic.
    fn lower_array_op<'b>(
        &self,
        block: &'b Block<'c>,
        env: &mut Env<'c, 'b, 'tcx>,
        e: &Expr<'tcx>,
        op: ArrayFn,
        args: &'tcx [Expr<'tcx>],
    ) -> Result<Option<Value<'c, 'b>>> {
        match op {
            ArrayFn::Get => self.array_get(block, env, e, args).map(Some),
            ArrayFn::Set => self.array_set(block, env, args).map(Some),
            ArrayFn::Splat => self.array_splat(block, env, e, args).map(Some),
            ArrayFn::Tabulate => self.array_tabulate(block, env, e, args).map(Some),
            ArrayFn::Fold => self.array_fold(block, env, e, args).map(Some),
            ArrayFn::Dim => self.array_dim(block, env, args).map(Some),
            ArrayFn::UnsafeDataPtr => self.array_data_ptr(block, env, args).map(Some),
        }
    }

    fn array_extent_operands<'b>(
        &self,
        block: &'b Block<'c>,
        env: &mut Env<'c, 'b, 'tcx>,
        args: &'tcx [Expr<'tcx>],
    ) -> Result<Vec<Value<'c, 'b>>> {
        let mut extents = Vec::new();
        let loc = self.loc();
        for arg in args {
            let raw = self
                .expr(block, env, arg)?
                .ok_or_else(|| LoweringError("array extent is unit".into()))?;
            let extent = self.append(
                block,
                arith::index_castui(raw, Type::index(self.context), loc),
            );
            let back = self.append(
                block,
                arith::index_castui(extent, IntegerType::new(self.context, 64).into(), loc),
            );
            let fits = self.append(
                block,
                arith::cmpi(self.context, CmpiPredicate::Eq, raw, back, loc),
            );
            self.runtime_assert(block, fits, "array extent exceeds target index width");
            extents.push(extent);
        }
        Ok(extents)
    }

    fn runtime_assert(&self, block: &Block<'c>, condition: Value<'c, '_>, message: &str) {
        block.append_operation(
            OperationBuilder::new("cf.assert", self.loc())
                .add_operands(&[condition])
                .add_attributes(&[(
                    Identifier::new(self.context, "msg"),
                    StringAttribute::new(self.context, message).into(),
                )])
                .build()
                .expect("valid cf.assert"),
        );
    }

    fn device_extent<'b>(
        &self,
        block: &'b Block<'c>,
        array: Value<'c, 'b>,
        dimension: usize,
    ) -> Value<'c, 'b> {
        self.append(
            block,
            OperationBuilder::new("reussir.array.device_extent", self.loc())
                .add_operands(&[array])
                .add_attributes(&[(
                    Identifier::new(self.context, "dimension"),
                    IntegerAttribute::new(
                        IntegerType::new(self.context, 64).into(),
                        dimension as i64,
                    )
                    .into(),
                )])
                .add_results(&[Type::index(self.context)])
                .build()
                .expect("valid device extent"),
        )
    }

    /// How a vector lies in memory: the type that is loaded and stored, the
    /// alignment of one lane in bytes, and whether the vector is a mask. A
    /// mask is a byte per lane; any other vector is itself.
    fn simd_memory(&self, ty: Ty<'tcx>) -> Result<(Type<'c>, u64, bool)> {
        let TyKind::Simd {
            elem,
            dims,
            scalable,
        } = *ty.kind()
        else {
            return err("vector memory layout requested for a non-vector type");
        };
        let extents: Vec<i64> = dims.iter().map(|&d| d as i64).collect();
        match *elem.kind() {
            TyKind::Bool => {
                let byte = IntegerType::new(self.context, 8).into();
                let bytes = reussir_backend::dialect::ty::vector(byte, &extents, scalable);
                Ok((bytes, 1, true))
            }
            TyKind::Int(IntTy::Signed(w) | IntTy::Unsigned(w)) => {
                Ok((self.tys.mlir_ty(ty)?, u64::from(w).div_ceil(8), false))
            }
            TyKind::Fp(reussir_core::semi::ty::FpTy::Ieee(w)) => {
                Ok((self.tys.mlir_ty(ty)?, u64::from(w) / 8, false))
            }
            _ => err("vector lane type has no memory layout"),
        }
    }

    /// The vector of byte lanes `bytes` with every lane zero.
    fn simd_bytes_zero<'b>(&self, block: &'b Block<'c>, bytes: Type<'c>) -> Value<'c, 'b> {
        let loc = self.loc();
        let byte = IntegerType::new(self.context, 8).into();
        let zero = self.append(
            block,
            arith::constant(self.context, IntegerAttribute::new(byte, 0).into(), loc),
        );
        self.append(block, builders::vector_broadcast(zero, bytes, loc))
    }

    /// The values of a constant sequence of integers given as an operand.
    fn simd_const_seq(e: &Expr<'tcx>) -> Result<Vec<i64>> {
        use reussir_core::semi::const_eval::{ConstScalar, ConstValue};
        let ExprKind::ConstSeq(elems) = e.kind else {
            return err("a vector shape operation takes a constant sequence");
        };
        elems
            .iter()
            .map(|v| match v {
                ConstValue::Scalar(ConstScalar::Int(n)) => i64::try_from(n)
                    .map_err(|_| LoweringError("vector position is out of range".into())),
                _ => err("vector positions are integers"),
            })
            .collect()
    }

    /// The `core::simd` operations that change the shape of vectors. Their
    /// positions are constant operands, read here and never evaluated.
    fn lower_simd_shape<'b>(
        &self,
        block: &'b Block<'c>,
        env: &mut Env<'c, 'b, 'tcx>,
        e: &Expr<'tcx>,
        func: reussir_core::intrinsic::SimdFn,
        args: &'tcx [Expr<'tcx>],
    ) -> Result<Value<'c, 'b>> {
        use builders::{dense_i64_array, i64_array, i64_attribute, vector_operation};
        use reussir_core::intrinsic::SimdFn;
        let loc = self.loc();
        let context = self.context;
        let result = self.tys.mlir_ty(e.ty)?;
        let mut vector = |a: &'tcx Expr<'tcx>| {
            self.expr(block, env, a)?
                .ok_or_else(|| LoweringError("vector operand produced no value".into()))
        };
        let ones = |n: usize| vec![1i64; n];
        let built = match func {
            SimdFn::ShapeCast => builders::vector_shape_cast(vector(&args[0])?, result, loc),
            SimdFn::Bitcast => {
                vector_operation("vector.bitcast", &[vector(&args[0])?], &[result], &[], loc)
            }
            SimdFn::Broadcast => builders::vector_broadcast(vector(&args[0])?, result, loc),
            SimdFn::Transpose => {
                let order = dense_i64_array(context, &Self::simd_const_seq(&args[1])?);
                vector_operation(
                    "vector.transpose",
                    &[vector(&args[0])?],
                    &[result],
                    &[("permutation", order)],
                    loc,
                )
            }
            SimdFn::Shuffle => {
                let picks = dense_i64_array(context, &Self::simd_const_seq(&args[2])?);
                let operands = [vector(&args[0])?, vector(&args[1])?];
                vector_operation(
                    "vector.shuffle",
                    &operands,
                    &[result],
                    &[("mask", picks)],
                    loc,
                )
            }
            SimdFn::Interleave => {
                let operands = [vector(&args[0])?, vector(&args[1])?];
                vector_operation("vector.interleave", &operands, &[result], &[], loc)
            }
            SimdFn::DeinterleaveEven | SimdFn::DeinterleaveOdd => {
                let halves = block.append_operation(vector_operation(
                    "vector.deinterleave",
                    &[vector(&args[0])?],
                    &[result, result],
                    &[],
                    loc,
                ));
                let half = usize::from(func == SimdFn::DeinterleaveOdd);
                return Ok(halves.result(half).expect("deinterleave result").into());
            }
            SimdFn::Slice => {
                let offsets = Self::simd_const_seq(&args[1])?;
                let sizes = Self::simd_const_seq(&args[2])?;
                let strides = ones(offsets.len());
                vector_operation(
                    "vector.extract_strided_slice",
                    &[vector(&args[0])?],
                    &[result],
                    &[
                        ("offsets", i64_array(context, &offsets)),
                        ("sizes", i64_array(context, &sizes)),
                        ("strides", i64_array(context, &strides)),
                    ],
                    loc,
                )
            }
            SimdFn::InsertSlice => {
                let offsets = Self::simd_const_seq(&args[2])?;
                let rank = match args[1].ty.kind() {
                    TyKind::Simd { dims, .. } => dims.len(),
                    _ => return err("an inserted slice is a vector"),
                };
                let operands = [vector(&args[1])?, vector(&args[0])?];
                vector_operation(
                    "vector.insert_strided_slice",
                    &operands,
                    &[result],
                    &[
                        ("offsets", i64_array(context, &offsets)),
                        ("strides", i64_array(context, &ones(rank))),
                    ],
                    loc,
                )
            }
            SimdFn::ScalableExtract | SimdFn::ScalableInsert => {
                let insert = func == SimdFn::ScalableInsert;
                let ExprKind::ConstInt(pos) = args[1 + usize::from(insert)].kind else {
                    return err("a scalable sub-vector position is a literal");
                };
                let pos = i64::try_from(pos)
                    .map_err(|_| LoweringError("vector position is out of range".into()))?;
                let pos = [("pos", i64_attribute(context, pos))];
                match insert {
                    false => vector_operation(
                        "vector.scalable.extract",
                        &[vector(&args[0])?],
                        &[result],
                        &pos,
                        loc,
                    ),
                    true => {
                        let operands = [vector(&args[1])?, vector(&args[0])?];
                        vector_operation("vector.scalable.insert", &operands, &[result], &pos, loc)
                    }
                }
            }
            SimdFn::Outer => {
                let operands = [vector(&args[0])?, vector(&args[1])?];
                vector_operation("vector.outerproduct", &operands, &[result], &[], loc)
            }
            // Only the functions with a `shape()` are lowered here.
            _ => return err("not a vector shape operation"),
        };
        Ok(self.append(block, built))
    }

    /// A `core::simd` operation, as the `vector` dialect operation of the
    /// same meaning.
    fn lower_simd_intrinsic<'b>(
        &self,
        block: &'b Block<'c>,
        env: &mut Env<'c, 'b, 'tcx>,
        e: &Expr<'tcx>,
        func: reussir_core::intrinsic::SimdFn,
        args: &'tcx [Expr<'tcx>],
    ) -> Result<Option<Value<'c, 'b>>> {
        use builders::VectorPosition;
        use reussir_core::intrinsic::SimdFn;
        let loc = self.loc();
        if func.shape().is_some() {
            return self.lower_simd_shape(block, env, e, func, args).map(Some);
        }
        let mut values = Vec::with_capacity(args.len());
        for a in args.iter() {
            values.push(
                self.expr(block, env, a)?
                    .ok_or_else(|| LoweringError("vector operand produced no value".into()))?,
            );
        }
        // The pointers of the lanes of a gather or a scatter: `base` moved by
        // each index, counted in elements of the vector `ty`.
        let lane_pointers = |ty: Ty<'tcx>, index: &Expr<'tcx>, indices: Value<'c, 'b>| {
            let (TyKind::Simd { dims, scalable, .. }, (_, size, _)) =
                (*ty.kind(), self.simd_memory(ty)?)
            else {
                return err("a gather or scatter takes a vector");
            };
            let extents: Vec<i64> = dims.iter().map(|&d| d as i64).collect();
            let i64_ty: Type = IntegerType::new(self.context, 64).into();
            let wide = reussir_backend::dialect::ty::vector(i64_ty, &extents, scalable);
            // Indices are widened by their own signedness.
            let indices = match *index.ty.kind() {
                TyKind::Simd { elem, .. } => match *elem.kind() {
                    TyKind::Int(IntTy::Signed(w)) if w < 64 => {
                        self.append(block, arith::extsi(indices, wide, loc))
                    }
                    TyKind::Int(IntTy::Unsigned(w)) if w < 64 => {
                        self.append(block, arith::extui(indices, wide, loc))
                    }
                    _ => indices,
                },
                _ => return err("a gather or scatter index is a vector"),
            };
            let size = self.append(
                block,
                arith::constant(
                    self.context,
                    IntegerAttribute::new(i64_ty, size as i64).into(),
                    loc,
                ),
            );
            let sizes = self.append(block, builders::vector_broadcast(size, wide, loc));
            let offsets = self.append(block, arith::muli(indices, sizes, loc));
            let pointer = reussir_backend::dialect::ty::generic_ptr(self.context);
            let pointers = reussir_backend::dialect::ty::vector(pointer, &extents, scalable);
            let bases = self.append(block, builders::vector_broadcast(values[0], pointers, loc));
            Ok(self.append(
                block,
                builders::ptr_add(bases, offsets, builders::PtrAddFlags::None, loc),
            ))
        };
        // The writes have no result; lanes are aligned as one lane is.
        match func {
            SimdFn::Store => {
                let (_, align, _) = self.simd_memory(args[1].ty)?;
                block.append_operation(builders::ptr_masked_store(
                    values[1], values[0], values[2], align, loc,
                ));
                return Ok(None);
            }
            SimdFn::StoreCompress => {
                block.append_operation(builders::ptr_compress_store(
                    values[1], values[0], values[2], loc,
                ));
                return Ok(None);
            }
            SimdFn::Scatter => {
                let (_, align, _) = self.simd_memory(args[2].ty)?;
                let pointers = lane_pointers(args[2].ty, &args[1], values[1])?;
                block.append_operation(builders::ptr_scatter(
                    values[2], pointers, values[3], align, loc,
                ));
                return Ok(None);
            }
            // Every other function has a result.
            _ => {}
        }
        let result = self.tys.mlir_ty(e.ty)?;
        // The indices of `extract` and `insert`, from operand `first` on: a
        // literal is a static position, anything else an `index` value.
        let positions = |first: usize| {
            args[first..]
                .iter()
                .zip(&values[first..])
                .map(|(index, &value)| match index.kind {
                    ExprKind::ConstInt(n) => i64::try_from(n)
                        .map(VectorPosition::Static)
                        .map_err(|_| LoweringError("vector index is out of range".into())),
                    _ => {
                        let index_ty = Type::index(self.context);
                        Ok(VectorPosition::Dynamic(
                            self.append(block, arith::index_castui(value, index_ty, loc)),
                        ))
                    }
                })
                .collect::<Result<Vec<_>>>()
        };
        let built = match func {
            SimdFn::Splat => builders::vector_broadcast(values[0], result, loc),
            SimdFn::Step => builders::vector_step(result, loc),
            SimdFn::Vscale => {
                let vscale = self.append(block, builders::vector_vscale(self.context, loc));
                arith::index_castui(vscale, result, loc)
            }
            SimdFn::SwizzleLanes => builders::vector_swizzle_lanes(result, loc),
            SimdFn::FromElements => builders::vector_from_elements(&values, result, loc),
            SimdFn::Extract => {
                builders::vector_extract(self.context, values[0], &positions(1)?, result, loc)
            }
            SimdFn::Insert => {
                builders::vector_insert(self.context, values[1], values[0], &positions(2)?, loc)
            }
            SimdFn::Select => arith::select(values[0], values[1], values[2], loc),
            SimdFn::Swizzle => {
                // One lane at a time. Instruction selection makes one
                // shuffle of this where the target has one for the type.
                let (table_lane, index_lane, lanes) = match (args[0].ty.kind(), args[1].ty.kind()) {
                    (
                        TyKind::Simd {
                            elem: table, dims, ..
                        },
                        TyKind::Simd { elem: index, .. },
                    ) => (
                        self.tys.mlir_ty(*table)?,
                        self.tys.mlir_ty(*index)?,
                        dims.first().copied().unwrap_or(0),
                    ),
                    _ => return Err(LoweringError("swizzle takes two vectors".into())),
                };
                let index_ty = Type::index(self.context);
                let mut picked = values[0];
                let mut last = None;
                for lane in 0..lanes {
                    let here = [VectorPosition::Static(lane as i64)];
                    let at = self.append(
                        block,
                        builders::vector_extract(self.context, values[1], &here, index_lane, loc),
                    );
                    let at = self.append(block, arith::index_castui(at, index_ty, loc));
                    let value = self.append(
                        block,
                        builders::vector_extract(
                            self.context,
                            values[0],
                            &[VectorPosition::Dynamic(at)],
                            table_lane,
                            loc,
                        ),
                    );
                    let placed = builders::vector_insert(self.context, value, picked, &here, loc);
                    if lane + 1 == lanes {
                        last = Some(placed);
                    } else {
                        picked = self.append(block, placed);
                    }
                }
                last.ok_or_else(|| LoweringError("swizzle of a vector without lanes".into()))?
            }
            SimdFn::Load => {
                let (_, align, _) = self.simd_memory(e.ty)?;
                builders::ptr_masked_load(values[0], values[1], values[2], align, loc)
            }
            SimdFn::LoadExpand => builders::ptr_expand_load(values[0], values[1], values[2], loc),
            SimdFn::Gather => {
                let (_, align, _) = self.simd_memory(e.ty)?;
                let pointers = lane_pointers(e.ty, &args[1], values[1])?;
                builders::ptr_gather(pointers, values[2], values[3], align, loc)
            }
            SimdFn::MaskFirst => {
                let TyKind::Simd { dims, scalable, .. } = *e.ty.kind() else {
                    return err("`core::simd::mask_first` makes a mask");
                };
                let index_ty = Type::index(self.context);
                let count_ty: Type = IntegerType::new(self.context, 64).into();
                let count = |n: u64| {
                    let n = IntegerAttribute::new(count_ty, n as i64).into();
                    self.append(block, arith::constant(self.context, n, loc))
                };
                match (values.as_slice(), scalable) {
                    // A scalable mask of one dimension: the lanes whose
                    // index is below the count, compared unsigned, which is
                    // one `whilelo` on SVE.
                    (&[n], true) => builders::get_active_lane_mask(count(0), n, result, loc),
                    // A fixed mask, or one of several dimensions.
                    // `vector.create_mask` reads a count as signed, so a
                    // count past the extent is first brought down to it.
                    _ => {
                        let last = dims.len() - 1;
                        let mut counts = Vec::with_capacity(values.len());
                        for (dim, (&n, &extent)) in values.iter().zip(dims).enumerate() {
                            let extent = count(extent);
                            let extent = if scalable && dim == last {
                                let vscale =
                                    self.append(block, builders::vector_vscale(self.context, loc));
                                let vscale =
                                    self.append(block, arith::index_castui(vscale, count_ty, loc));
                                self.append(block, arith::muli(vscale, extent, loc))
                            } else {
                                extent
                            };
                            let n = self.append(block, arith::minui(n, extent, loc));
                            counts.push(self.append(block, arith::index_castui(n, index_ty, loc)));
                        }
                        builders::vector_create_mask(&counts, result, loc)
                    }
                }
            }
            SimdFn::Any | SimdFn::All | SimdFn::Count | SimdFn::FirstSet => {
                use builders::VectorCombiningKind as Kind;
                let TyKind::Simd { dims, scalable, .. } = *args[0].ty.kind() else {
                    return err("a mask operation takes a mask");
                };
                // A reduction reads one dimension, so several are flattened.
                let lanes = dims.iter().product::<u64>() as i64;
                let i1 = IntegerType::new(self.context, 1).into();
                let i32_ty: Type = IntegerType::new(self.context, 32).into();
                let flat_ty = reussir_backend::dialect::ty::vector(i1, &[lanes], scalable);
                let counters = reussir_backend::dialect::ty::vector(i32_ty, &[lanes], scalable);
                let mask = match dims.len() {
                    1 => values[0],
                    _ => self.append(block, builders::vector_shape_cast(values[0], flat_ty, loc)),
                };
                let reduce = |kind, vector, ty| {
                    builders::vector_reduction(self.context, kind, vector, ty, None, loc)
                };
                match func {
                    SimdFn::Any => reduce(Kind::Or, mask, i1),
                    SimdFn::All => reduce(Kind::And, mask, i1),
                    SimdFn::Count => {
                        let ones = self.append(block, arith::extui(mask, counters, loc));
                        let total = self.append(block, reduce(Kind::Add, ones, i32_ty));
                        arith::extui(total, result, loc)
                    }
                    SimdFn::FirstSet => builders::vector_cttz_elts(mask, result, loc),
                    _ => return err("vector operation reached lowering unelaborated"),
                }
            }
            SimdFn::Lanes => return err("`core::simd::lanes` reached lowering unelaborated"),
            // A reduction (`reduce_add`, ...) or the masked form of one
            // (`reduce_add_masked`, ...).
            _ if func.unmasked().unwrap_or(func).reduction().is_some() => {
                use builders::VectorCombiningKind as Kind;
                let masked = func.unmasked();
                let func = masked.unwrap_or(func);
                use reussir_backend::melior::ir::attribute::FloatAttribute;
                let TyKind::Simd {
                    elem,
                    dims,
                    scalable,
                } = *args[0].ty.kind()
                else {
                    return err("a reduction takes a vector");
                };
                let lane = self.tys.mlir_ty(elem)?;
                let width = match elem.kind() {
                    TyKind::Int(IntTy::Signed(w) | IntTy::Unsigned(w)) => u32::from(*w),
                    _ => 1,
                };
                let float = matches!(elem.kind(), TyKind::Fp(_));
                let signed = matches!(elem.kind(), TyKind::Int(IntTy::Signed(_)));
                // A reduction reads one dimension, so several are flattened.
                let lanes = dims.iter().product::<u64>() as i64;
                let flat = reussir_backend::dialect::ty::vector(lane, &[lanes], scalable);
                let flatten = |value, ty| match dims.len() {
                    1 => value,
                    _ => self.append(block, builders::vector_shape_cast(value, ty, loc)),
                };
                // The kind, and the value a lane contributes when it is
                // masked off: the identity of the combination.
                let int_min = if width >= 64 {
                    i64::MIN
                } else {
                    -(1i64 << (width - 1))
                };
                let (kind, identity, float_identity) = match (func, float, signed) {
                    (SimdFn::ReduceAdd | SimdFn::ReduceAddReassoc, ..) => (Kind::Add, 0, -0.0),
                    (SimdFn::ReduceMul | SimdFn::ReduceMulReassoc, ..) => (Kind::Mul, 1, 1.0),
                    (SimdFn::ReduceMin, true, _) => (Kind::MinNumF, 0, f64::INFINITY),
                    (SimdFn::ReduceMin, false, true) => (Kind::MinSI, !int_min, 0.0),
                    (SimdFn::ReduceMin, false, false) => (Kind::MinUI, -1, 0.0),
                    (SimdFn::ReduceMax, true, _) => (Kind::MaxNumF, 0, f64::NEG_INFINITY),
                    (SimdFn::ReduceMax, false, true) => (Kind::MaxSI, int_min, 0.0),
                    (SimdFn::ReduceMax, false, false) => (Kind::MaxUI, 0, 0.0),
                    (SimdFn::ReduceAnd, ..) => (Kind::And, -1, 0.0),
                    (SimdFn::ReduceOr, ..) => (Kind::Or, 0, 0.0),
                    (SimdFn::ReduceXor, ..) => (Kind::Xor, 0, 0.0),
                    _ => return err("vector operation reached lowering unelaborated"),
                };
                let mut vector = flatten(values[0], flat);
                if masked.is_some() {
                    let i1 = IntegerType::new(self.context, 1).into();
                    let mask_ty = reussir_backend::dialect::ty::vector(i1, &[lanes], scalable);
                    let mask = flatten(values[1], mask_ty);
                    let attribute: Attribute = match float {
                        true => FloatAttribute::new(self.context, lane, float_identity).into(),
                        false => IntegerAttribute::new(lane, identity).into(),
                    };
                    let scalar = self.append(block, arith::constant(self.context, attribute, loc));
                    let spread = self.append(block, builders::vector_broadcast(scalar, flat, loc));
                    vector = self.append(block, arith::select(mask, vector, spread, loc));
                }
                let reassoc = matches!(func, SimdFn::ReduceAddReassoc | SimdFn::ReduceMulReassoc);
                let fastmath = reassoc.then(|| {
                    Attribute::parse(self.context, "#arith.fastmath<reassoc>")
                        .expect("valid fastmath attribute")
                });
                builders::vector_reduction(self.context, kind, vector, lane, fastmath, loc)
            }
            _ => {
                // The lanewise operations: the lane type of the operands
                // picks the integer, unsigned or floating-point form.
                let TyKind::Simd { elem, .. } = *args[0].ty.kind() else {
                    return err("a lanewise vector operation takes vectors");
                };
                let operands = self.tys.mlir_ty(args[0].ty)?;
                let lane = self.tys.mlir_ty(elem)?;
                let float = matches!(elem.kind(), TyKind::Fp(_));
                let signed = matches!(elem.kind(), TyKind::Int(IntTy::Signed(_)));
                let (func, masked) = match func.unmasked() {
                    Some(unmasked) => (unmasked, true),
                    None => (func, false),
                };
                let Some((arity, _, compares)) = func.lanewise() else {
                    return err("vector operation reached lowering unelaborated");
                };
                // The mask follows the vectors.
                let mask = masked.then(|| values[arity]);
                let a = values[0];
                let b = if arity >= 2 { values[1] } else { a };
                // Every lane set to an integer constant, for `neg` and `not`.
                let all = |n: i64| {
                    let constant = self.append(
                        block,
                        arith::constant(self.context, IntegerAttribute::new(lane, n).into(), loc),
                    );
                    self.append(block, builders::vector_broadcast(constant, operands, loc))
                };
                let unary = |name: &str| {
                    OperationBuilder::new(name, loc)
                        .add_operands(&[a])
                        .add_results(&[operands])
                        .build()
                        .map_err(|_| LoweringError("invalid lanewise vector operation".into()))
                };
                let cmp = |int: [CmpiPredicate; 2], fp: CmpfPredicate| match float {
                    true => arith::cmpf(self.context, fp, a, b, loc),
                    false => arith::cmpi(self.context, int[usize::from(signed)], a, b, loc),
                };
                // A masked lane must not trap: its integer divisor becomes one.
                let b = match mask {
                    Some(mask) if !float && matches!(func, SimdFn::Div | SimdFn::Rem) => {
                        self.append(block, arith::select(mask, b, all(1), loc))
                    }
                    _ => b,
                };
                use CmpfPredicate as F;
                use CmpiPredicate as I;
                let unmasked = match (func, float, signed) {
                    (SimdFn::Add, false, _) => arith::addi(a, b, loc),
                    (SimdFn::Add, true, _) => arith::addf(a, b, loc),
                    (SimdFn::Sub, false, _) => arith::subi(a, b, loc),
                    (SimdFn::Sub, true, _) => arith::subf(a, b, loc),
                    (SimdFn::Mul, false, _) => arith::muli(a, b, loc),
                    (SimdFn::Mul, true, _) => arith::mulf(a, b, loc),
                    (SimdFn::Div, true, _) => arith::divf(a, b, loc),
                    (SimdFn::Div, false, true) => arith::divsi(a, b, loc),
                    (SimdFn::Div, false, false) => arith::divui(a, b, loc),
                    (SimdFn::Rem, true, _) => arith::remf(a, b, loc),
                    (SimdFn::Rem, false, true) => arith::remsi(a, b, loc),
                    (SimdFn::Rem, false, false) => arith::remui(a, b, loc),
                    // `melior` has no builder for `arith.minnumf`.
                    (SimdFn::Min, true, _) => OperationBuilder::new("arith.minnumf", loc)
                        .add_operands(&[a, b])
                        .add_results(&[operands])
                        .build()
                        .map_err(|_| LoweringError("invalid `arith.minnumf`".into()))?,
                    (SimdFn::Min, false, true) => arith::minsi(a, b, loc),
                    (SimdFn::Min, false, false) => arith::minui(a, b, loc),
                    (SimdFn::Max, true, _) => arith::maxnumf(a, b, loc),
                    (SimdFn::Max, false, true) => arith::maxsi(a, b, loc),
                    (SimdFn::Max, false, false) => arith::maxui(a, b, loc),
                    (SimdFn::Neg, true, _) => arith::negf(a, loc),
                    (SimdFn::Neg, false, _) => arith::subi(all(0), a, loc),
                    (SimdFn::Abs, true, _) => unary("math.absf")?,
                    (SimdFn::Abs, false, _) => unary("math.absi")?,
                    (SimdFn::And, ..) => arith::andi(a, b, loc),
                    (SimdFn::Or, ..) => arith::ori(a, b, loc),
                    (SimdFn::Xor, ..) => arith::xori(a, b, loc),
                    (SimdFn::Not, ..) => arith::xori(a, all(-1), loc),
                    (SimdFn::Shl, ..) => arith::shli(a, b, loc),
                    (SimdFn::Shr, _, true) => arith::shrsi(a, b, loc),
                    (SimdFn::Shr, _, false) => arith::shrui(a, b, loc),
                    (SimdFn::Fma, ..) => OperationBuilder::new("math.fma", loc)
                        .add_operands(&[a, b, values[2]])
                        .add_results(&[operands])
                        .build()
                        .map_err(|_| LoweringError("invalid `math.fma`".into()))?,
                    (SimdFn::Eq, ..) => cmp([I::Eq, I::Eq], F::Oeq),
                    (SimdFn::Ne, ..) => cmp([I::Ne, I::Ne], F::Une),
                    (SimdFn::Lt, ..) => cmp([I::Ult, I::Slt], F::Olt),
                    (SimdFn::Le, ..) => cmp([I::Ule, I::Sle], F::Ole),
                    (SimdFn::Gt, ..) => cmp([I::Ugt, I::Sgt], F::Ogt),
                    (SimdFn::Ge, ..) => cmp([I::Uge, I::Sge], F::Oge),
                    _ => return err("vector operation reached lowering unelaborated"),
                };
                match mask {
                    None => unmasked,
                    Some(mask) => {
                        let value = self.append(block, unmasked);
                        // A masked lane is false in a comparison and keeps
                        // the first operand otherwise.
                        match compares {
                            true => arith::andi(value, mask, loc),
                            false => arith::select(mask, value, a, loc),
                        }
                    }
                }
            }
        };
        Ok(Some(self.append(block, built)))
    }

    /// The pointer to the first element of an array: its memref view, moved
    /// to the memory space of the pointer and cast to it.
    fn array_data_ptr<'b>(
        &self,
        block: &'b Block<'c>,
        env: &mut Env<'c, 'b, 'tcx>,
        args: &'tcx [Expr<'tcx>],
    ) -> Result<Value<'c, 'b>> {
        let [base] = args else {
            return err("array data pointer expects an array");
        };
        let array = self
            .expr(block, env, base)?
            .ok_or_else(|| LoweringError("array is unit".into()))?;
        self.remember_temp(env, base, array);
        let loc = self.loc();
        let view = self.array_view_of(block, array, base.ty)?;
        let spaced = reussir_backend::dialect::ty::memref_in_generic_space(view.r#type());
        let view = self.append(block, builders::memref_memory_space_cast(view, spaced, loc));
        let ptr_ty = reussir_backend::dialect::ty::generic_ptr(self.context);
        Ok(self.append(block, builders::ptr_to_ptr(view, ptr_ty, loc)))
    }

    fn array_dim<'b>(
        &self,
        block: &'b Block<'c>,
        env: &mut Env<'c, 'b, 'tcx>,
        args: &'tcx [Expr<'tcx>],
    ) -> Result<Value<'c, 'b>> {
        if args.len() != 2 {
            return err("array dim expects an array and an axis");
        }
        let rank = match (args[0].ty.array(), args[0].ty.kind()) {
            (Some((_, dims, _)), _) => dims.len(),
            (None, TyKind::DevArray { dims, .. }) => dims.len(),
            (None, _) => return err("array dim expects an array"),
        };
        let array = self
            .expr(block, env, &args[0])?
            .ok_or_else(|| LoweringError("array is unit".into()))?;
        self.remember_temp(env, &args[0], array);
        let axis = self
            .expr(block, env, &args[1])?
            .ok_or_else(|| LoweringError("array axis is unit".into()))?;
        let loc = self.loc();
        let u64ty = IntegerType::new(self.context, 64).into();
        let rank_value = self.append(
            block,
            arith::constant(
                self.context,
                IntegerAttribute::new(u64ty, rank as i64).into(),
                loc,
            ),
        );
        let valid = self.append(
            block,
            arith::cmpi(self.context, CmpiPredicate::Ult, axis, rank_value, loc),
        );
        self.runtime_assert(block, valid, "array dimension is outside the rank");
        let extent = if matches!(args[0].ty.kind(), TyKind::DevArray { .. }) {
            let mut value = self.index_const(block, 0);
            for i in 0..rank {
                let size = self.device_extent(block, array, i);
                let index = self.append(
                    block,
                    arith::constant(
                        self.context,
                        IntegerAttribute::new(u64ty, i as i64).into(),
                        loc,
                    ),
                );
                let selected = self.append(
                    block,
                    arith::cmpi(self.context, CmpiPredicate::Eq, axis, index, loc),
                );
                value = self.append(block, arith::select(selected, size, value, loc));
            }
            value
        } else {
            let view = self.array_view_of(block, array, args[0].ty)?;
            let axis = self.append(
                block,
                arith::index_castui(axis, Type::index(self.context), loc),
            );
            self.append(block, memref::dim(view, axis, loc))
        };
        Ok(self.append(block, arith::index_castui(extent, u64ty, loc)))
    }

    fn lower_pjrt_intrinsic<'b>(
        &self,
        block: &'b Block<'c>,
        env: &mut Env<'c, 'b, 'tcx>,
        e: &Expr<'tcx>,
        op: reussir_core::intrinsic::PjrtFn,
        args: &'tcx [Expr<'tcx>],
    ) -> Result<Option<Value<'c, 'b>>> {
        use reussir_core::intrinsic::PjrtFn;
        reussir_core::intrinsic::validate_pjrt(
            op,
            e.ty,
            &args.iter().map(|e| e.ty).collect::<Vec<_>>(),
        )
        .map_err(|e| LoweringError(e.into()))?;
        if op == PjrtFn::Dim {
            return self.array_dim(block, env, args).map(Some);
        }
        let loc = self.loc();
        let upload = |host, result| {
            OperationBuilder::new("reussir.array.to_device", loc)
                .add_operands(&[host])
                .add_results(&[result])
                .build()
                .expect("valid device upload")
        };
        if op == PjrtFn::Alloc {
            let TyKind::DevArray { elem, dims, .. } = *e.ty.kind() else {
                return err("device allocation requires a DevArray result");
            };
            let count = dims
                .iter()
                .filter(|&&d| d == reussir_core::semi::ty::DYNAMIC_EXTENT)
                .count();
            if args.len() != count + 1 || args[count].ty != elem {
                return err("invalid device allocation extent or element types");
            }
            let host_ty = self.tcx.mk_array(elem, dims);
            let host_expr = Expr { ty: host_ty, ..*e };
            let host = self.array_splat(block, env, &host_expr, args)?;
            let view = self.array_view_of(block, host, host_ty)?;
            let result = self.append(block, upload(view, self.tys.mlir_ty(e.ty)?));
            self.emit_dec(block, host, host_ty)?;
            return Ok(Some(result));
        }
        let [base] = args else {
            return err("device transfer requires one array");
        };
        let (host_value_ty, device_ty) = if op == PjrtFn::Upload {
            (base.ty, e.ty)
        } else {
            (e.ty, base.ty)
        };
        let TyKind::DevArray { elem, dims, .. } = *device_ty.kind() else {
            return err("device transfer requires a DevArray");
        };
        let scalar = dims.is_empty();
        let host_ty = self.tcx.mk_array(elem, dims);
        if host_value_ty != if scalar { elem } else { host_ty } {
            return err("device transfer shape and scalar type must match");
        }
        if op == PjrtFn::Upload && scalar {
            let host_expr = Expr { ty: host_ty, ..*e };
            let host = self.array_splat(block, env, &host_expr, args)?;
            let view = self.array_view_of(block, host, host_ty)?;
            let result = self.append(block, upload(view, self.tys.mlir_ty(device_ty)?));
            self.emit_dec(block, host, host_ty)?;
            return Ok(Some(result));
        }
        let array = self
            .expr(block, env, base)?
            .ok_or_else(|| LoweringError("transfer operand is unit".into()))?;
        self.remember_temp(env, base, array);
        let result = if op == PjrtFn::Upload {
            let view = self.array_view_of(block, array, host_ty)?;
            self.append(block, upload(view, self.tys.mlir_ty(device_ty)?))
        } else {
            let extents: Vec<_> = dims
                .iter()
                .enumerate()
                .filter(|(_, d)| **d == reussir_core::semi::ty::DYNAMIC_EXTENT)
                .map(|(i, _)| self.device_extent(block, array, i))
                .collect();
            // This fresh allocation cannot escape before the synchronous copy
            // initializes its entire logical payload.
            let host = self.append(
                block,
                builders::array_create(
                    self.context,
                    &extents,
                    Region::new(),
                    self.tys.mlir_ty(host_ty)?,
                    loc,
                ),
            );
            let view = self.array_view_of(block, host, host_ty)?;
            block.append_operation(
                OperationBuilder::new("reussir.array.to_host", loc)
                    .add_operands(&[array, view])
                    .build()
                    .expect("valid device download"),
            );
            if scalar {
                let value = self.append(block, memref::load(view, &[], loc));
                self.emit_dec(block, host, host_ty)?;
                value
            } else {
                host
            }
        };
        Ok(Some(result))
    }

    /// The extents of an array-typed MIR type.
    fn array_dims(ty: Ty<'tcx>) -> Result<&'tcx [u64]> {
        match ty.array() {
            Some((_, dims, _)) => Ok(dims),
            None => err("array operation on a non-array type"),
        }
    }

    /// The `memref<dims x elem>` view type of an array-typed `ty`.
    fn memref_of(&self, ty: Ty<'tcx>) -> Result<Type<'c>> {
        let Some((elem, dims, _)) = ty.array() else {
            return err("array view requested for a non-array type");
        };
        let elem = self.tys.mlir_ty(elem)?;
        let dynamic = reussir_core::semi::ty::has_dynamic_extent(dims);
        let shape: Vec<i64> = dims
            .iter()
            .map(|&d| {
                if d == reussir_core::semi::ty::DYNAMIC_EXTENT {
                    reussir_backend::dialect::ty::dynamic_dimension_size() as i64
                } else {
                    d as i64
                }
            })
            .collect();
        if dynamic {
            let dimensions = dims
                .iter()
                .map(|&d| {
                    if d == reussir_core::semi::ty::DYNAMIC_EXTENT {
                        "?".to_string()
                    } else {
                        d.to_string()
                    }
                })
                .collect::<Vec<_>>()
                .join("x");
            let strides = vec!["?"; dims.len()].join(", ");
            Type::parse(
                self.context,
                &format!("memref<{dimensions}x{elem}, strided<[{strides}], offset: ?>>"),
            )
            .ok_or_else(|| LoweringError("invalid dynamic array view type".into()))
        } else {
            Ok(MemRefType::new(elem, &shape, None, None).into())
        }
    }

    /// Borrow an rc array and materialize the memref view of its payload.
    fn array_view_of<'b>(
        &self,
        block: &'b Block<'c>,
        rc_val: Value<'c, 'b>,
        arr_ty: Ty<'tcx>,
    ) -> Result<Value<'c, 'b>> {
        let loc = self.loc();
        let inner = self.tys.array_inner_of(arr_ty)?;
        let atomic = arr_ty.array().is_some_and(|(.., atomic)| atomic);
        let ref_ty = self.tys.unspecified_ref_type_in(inner, atomic);
        let borrowed = self.append(
            block,
            dialect::rc_borrow(self.context, ref_ty, rc_val, loc).into(),
        );
        let view_ty = self.memref_of(arr_ty)?;
        Ok(self.append(
            block,
            dialect::array_view(self.context, view_ty, borrowed, loc).into(),
        ))
    }

    /// Lower `i64` index expressions and bounds-check them against `dims`:
    /// each index is cast to `index` (a negative value wraps to a huge
    /// unsigned one) and compared `ult` against its extent, the verdicts
    /// and-reduced into one guard. The caller sinks the access into the
    /// guarded branch ([`Self::guarded`]); statically provable checks fold
    /// away downstream (the comparisons are against constant extents).
    fn checked_indices<'b>(
        &self,
        block: &'b Block<'c>,
        env: &mut Env<'c, 'b, 'tcx>,
        idx_exprs: &'tcx [Expr<'tcx>],
        dims: &[u64],
        view: Value<'c, 'b>,
    ) -> Result<(Vec<Value<'c, 'b>>, Value<'c, 'b>)> {
        let loc = self.loc();
        let index_ty = Type::index(self.context);
        let mut idxs = Vec::with_capacity(idx_exprs.len());
        let mut ok: Option<Value<'c, 'b>> = None;
        for (axis, (ie, &d)) in idx_exprs.iter().zip(dims).enumerate() {
            let raw = self
                .expr(block, env, ie)?
                .ok_or_else(|| LoweringError("array index is unit".into()))?;
            let idx = self.append(block, arith::index_cast(raw, index_ty, loc));
            let axis_value = self.index_const(block, axis as i64);
            let ext = if d == reussir_core::semi::ty::DYNAMIC_EXTENT {
                self.append(block, memref::dim(view, axis_value, loc))
            } else {
                self.index_const(block, d as i64)
            };
            let in_range = self.append(
                block,
                arith::cmpi(self.context, CmpiPredicate::Ult, idx, ext, loc),
            );
            // A narrowing index cast must not turn an out-of-range i64 into
            // an otherwise valid index on targets with 32-bit indices.
            let back = self.append(
                block,
                arith::index_cast(idx, IntegerType::new(self.context, 64).into(), loc),
            );
            let fits = self.append(
                block,
                arith::cmpi(self.context, CmpiPredicate::Eq, raw, back, loc),
            );
            let in_range = self.append(block, arith::andi(in_range, fits, loc));
            ok = Some(match ok {
                None => in_range,
                Some(acc) => self.append(block, arith::andi(acc, in_range, loc)),
            });
            idxs.push(idx);
        }
        let ok = ok.unwrap_or_else(|| {
            self.append(
                block,
                arith::constant(
                    self.context,
                    IntegerAttribute::new(IntegerType::new(self.context, 1).into(), 1).into(),
                    loc,
                ),
            )
        });
        Ok((idxs, ok))
    }

    /// An access guarded by a bounds verdict: an `scf.if` whose then-branch
    /// is the access itself (built by `body`, yielding the result) and whose
    /// else-branch panics — yielding a poison of the result type, since the
    /// branch must still produce one past the (aborting) panic.
    fn guarded<'b>(
        &self,
        block: &'b Block<'c>,
        ok: Value<'c, 'b>,
        result_ty: Type<'c>,
        body: impl FnOnce(&Block<'c>) -> Result<()>,
    ) -> Result<Value<'c, 'b>> {
        let loc = self.loc();
        let then_block = Block::new(&[]);
        body(&then_block)?;
        let then_region = Region::new();
        then_region.append_block(then_block);
        let else_block = Block::new(&[]);
        else_block.append_operation(
            dialect::panic(
                self.context,
                StringAttribute::new(self.context, "array index out of bounds"),
                loc,
            )
            .into(),
        );
        let poison = else_block
            .append_operation(builders::poison(self.context, result_ty, loc))
            .result(0)
            .expect("poison result")
            .into();
        else_block.append_operation(scf::r#yield(&[poison], loc));
        let else_region = Region::new();
        else_region.append_block(else_block);
        let guard =
            block.append_operation(scf::r#if(ok, &[result_ty], then_region, else_region, loc));
        Ok(guard.result(0).expect("guarded access result").into())
    }

    fn array_get<'b>(
        &self,
        block: &'b Block<'c>,
        env: &mut Env<'c, 'b, 'tcx>,
        e: &Expr<'tcx>,
        args: &'tcx [Expr<'tcx>],
    ) -> Result<Value<'c, 'b>> {
        let loc = self.loc();
        let base = &args[0];
        let dims = Self::array_dims(base.ty)?;
        let rc_val = self
            .expr(block, env, base)?
            .ok_or_else(|| LoweringError("array base is unit".into()))?;
        // A temporary base (e.g. `tabulate(…).get(i)`) is released *after*
        // this node by a value-keyed drop; stash it where that op looks.
        self.remember_temp(env, base, rc_val);
        let view = self.array_view_of(block, rc_val, base.ty)?;
        let (idxs, ok) = self.checked_indices(block, env, &args[1..], dims, view)?;
        let elem_ty = self.tys.mlir_ty(e.ty)?;
        self.guarded(block, ok, elem_ty, |then| {
            let loaded = then
                .append_operation(memref::load(view, &idxs, loc))
                .result(0)
                .expect("load result")
                .into();
            // An rc element is shared with the array: the caller receives an
            // owned +1 reference, the payload keeps its own.
            if self.tys.is_counted_word(e.ty) {
                self.emit_inc(then, loaded, e.ty)?;
            }
            then.append_operation(scf::r#yield(&[loaded], loc));
            Ok(())
        })
    }

    fn array_set<'b>(
        &self,
        block: &'b Block<'c>,
        env: &mut Env<'c, 'b, 'tcx>,
        args: &'tcx [Expr<'tcx>],
    ) -> Result<Value<'c, 'b>> {
        let loc = self.loc();
        let base = &args[0];
        let dims = Self::array_dims(base.ty)?;
        let rank = dims.len();
        let rc_val = self
            .expr(block, env, base)?
            .ok_or_else(|| LoweringError("array base is unit".into()))?;
        let view = self.array_view_of(block, rc_val, base.ty)?;
        let (idxs, ok) = self.checked_indices(block, env, &args[1..=rank], dims, view)?;
        let value = self
            .expr(block, env, &args[rank + 1])?
            .ok_or_else(|| LoweringError("array element is unit".into()))?;
        let memref_ty = self.memref_of(base.ty)?;
        let rc_ty = self.tys.mlir_ty(base.ty)?;
        let elem_ty = args[rank + 1].ty;
        self.guarded(block, ok, rc_ty, |then| {
            let body = Block::new(&[(memref_ty, loc)]);
            let view = body
                .argument(0)
                .expect("with_unique_view body takes the view")
                .into();
            // The store overwrites the old element: for an rc element that
            // reference is the payload's own, released here — inside the
            // unique view, so the slot is not shared with another array.
            if self.tys.is_counted_word(elem_ty) {
                let old = body
                    .append_operation(memref::load(view, &idxs, loc))
                    .result(0)
                    .expect("load result")
                    .into();
                self.emit_dec(&body, old, elem_ty)?;
            }
            body.append_operation(memref::store(value, view, &idxs, loc));
            body.append_operation(builders::scf_yield(None, loc));
            let region = Region::new();
            region.append_block(body);
            let updated = then
                .append_operation(builders::array_with_unique_view(rc_val, rc_ty, region, loc))
                .result(0)
                .expect("with_unique_view result")
                .into();
            then.append_operation(scf::r#yield(&[updated], loc));
            Ok(())
        })
    }
    /// Call an already-lowered kernel closure value with the given argument
    /// values: the frontend's standard chain — `uniqify → apply… → eval` —
    /// minus the pre-paying `rc.inc`, which the caller emits (per iteration
    /// for a loop). Returns the result value (`None` for a unit result).
    fn call_kernel<'b>(
        &self,
        block: &'b Block<'c>,
        closure: Value<'c, 'b>,
        kernel_ty: Ty<'tcx>,
        args: &[Value<'c, 'b>],
    ) -> Result<Option<Value<'c, 'b>>> {
        let loc = self.loc();
        let Some((params, ret, atomic)) = kernel_ty.closure() else {
            return err("array kernel is not a closure");
        };
        let target_ty = self.tys.mlir_ty(kernel_ty)?;
        let mut chain = self.append(block, builders::closure_uniqify(closure, target_ty, loc));
        for (i, &arg) in args.iter().enumerate() {
            let applied_ty = self.tys.closure_type_in(&params[i + 1..], ret, atomic)?;
            chain = self.append(block, builders::closure_apply(arg, chain, applied_ty, loc));
        }
        let result_ty = if is_unit(ret) {
            None
        } else {
            Some(self.tys.mlir_ty(ret)?)
        };
        let op = block.append_operation(builders::closure_eval(chain, result_ty, loc));
        Ok(result_ty.map(|_| op.result(0).expect("eval result").into()))
    }

    fn array_splat<'b>(
        &self,
        block: &'b Block<'c>,
        env: &mut Env<'c, 'b, 'tcx>,
        e: &Expr<'tcx>,
        args: &'tcx [Expr<'tcx>],
    ) -> Result<Value<'c, 'b>> {
        let dims = Self::array_dims(e.ty)?;
        let count = dims
            .iter()
            .filter(|&&d| d == reussir_core::semi::ty::DYNAMIC_EXTENT)
            .count();
        let extents = self.array_extent_operands(block, env, &args[..count])?;
        let value = self
            .expr(block, env, &args[count])?
            .ok_or_else(|| LoweringError("array element is unit".into()))?;
        let loc = self.loc();
        let body = Block::new(&vec![(Type::index(self.context), loc); dims.len()]);
        let elem_ty = args[count].ty;
        let elem_rc = self.tys.is_counted_word(elem_ty);
        if elem_rc {
            self.emit_inc(&body, value, elem_ty)?;
        }
        body.append_operation(builders::scf_yield(Some(value), loc));
        let region = Region::new();
        region.append_block(body);
        let rc_val = self.append(
            block,
            builders::array_create(self.context, &extents, region, self.tys.mlir_ty(e.ty)?, loc),
        );
        if elem_rc {
            self.emit_dec(block, value, elem_ty)?;
        }
        Ok(rc_val)
    }

    fn array_tabulate<'b>(
        &self,
        block: &'b Block<'c>,
        env: &mut Env<'c, 'b, 'tcx>,
        e: &Expr<'tcx>,
        args: &'tcx [Expr<'tcx>],
    ) -> Result<Value<'c, 'b>> {
        let loc = self.loc();
        let dims = Self::array_dims(e.ty)?;
        let count = dims
            .iter()
            .filter(|&&d| d == reussir_core::semi::ty::DYNAMIC_EXTENT)
            .count();
        let extents = self.array_extent_operands(block, env, &args[..count])?;
        let kernel = &args[count];
        let closure = self
            .expr(block, env, kernel)?
            .ok_or_else(|| LoweringError("array kernel is unit".into()))?;
        let dims = Self::array_dims(e.ty)?;
        let body = Block::new(&vec![(Type::index(self.context), loc); dims.len()]);
        body.append_operation(dialect::rc_inc(self.context, closure, loc).into());
        let i64_ty = IntegerType::new(self.context, 64).into();
        let indices: Vec<_> = (0..dims.len())
            .map(|i| {
                self.append(
                    &body,
                    arith::index_cast(body.argument(i).expect("array index").into(), i64_ty, loc),
                )
            })
            .collect();
        let element = self
            .call_kernel(&body, closure, kernel.ty, &indices)?
            .ok_or_else(|| LoweringError("array kernel yields unit".into()))?;
        body.append_operation(builders::scf_yield(Some(element), loc));
        let region = Region::new();
        region.append_block(body);
        let rc_val = self.append(
            block,
            builders::array_create(self.context, &extents, region, self.tys.mlir_ty(e.ty)?, loc),
        );
        block.append_operation(dialect::rc_dec(self.context, closure, loc).into());
        Ok(rc_val)
    }

    fn array_fold<'b>(
        &self,
        block: &'b Block<'c>,
        env: &mut Env<'c, 'b, 'tcx>,
        e: &Expr<'tcx>,
        args: &'tcx [Expr<'tcx>],
    ) -> Result<Value<'c, 'b>> {
        let loc = self.loc();
        let base = &args[0];
        let dims = Self::array_dims(base.ty)?;
        let rc_val = self
            .expr(block, env, base)?
            .ok_or_else(|| LoweringError("array base is unit".into()))?;
        // A temporary base is released after the op by a value-keyed drop.
        self.remember_temp(env, base, rc_val);
        let view = self.array_view_of(block, rc_val, base.ty)?;
        let init = self
            .expr(block, env, &args[1])?
            .ok_or_else(|| LoweringError("fold accumulator is unit".into()))?;
        let kernel = &args[2];
        let closure = self
            .expr(block, env, kernel)?
            .ok_or_else(|| LoweringError("array kernel is unit".into()))?;
        let acc_ty = self.tys.mlir_ty(e.ty)?;
        let result = self.fold_nest(
            block,
            view,
            closure,
            kernel.ty,
            acc_ty,
            dims,
            Vec::new(),
            init,
        )?;
        block.append_operation(dialect::rc_dec(self.context, closure, loc).into());
        Ok(result)
    }

    /// The `scf.for` nest of `fold`: the accumulator threads through
    /// `iter_args` at every level; innermost, the kernel is called on
    /// `(acc, element)`.
    #[allow(clippy::too_many_arguments)]
    fn fold_nest<'b>(
        &self,
        block: &'b Block<'c>,
        view: Value<'c, 'b>,
        closure: Value<'c, 'b>,
        kernel_ty: Ty<'tcx>,
        acc_ty: Type<'c>,
        dims: &[u64],
        ivs: Vec<Value<'c, 'b>>,
        acc: Value<'c, 'b>,
    ) -> Result<Value<'c, 'b>> {
        let loc = self.loc();
        if dims.is_empty() {
            block.append_operation(dialect::rc_inc(self.context, closure, loc).into());
            let x = self.append(block, memref::load(view, &ivs, loc));
            return self
                .call_kernel(block, closure, kernel_ty, &[acc, x])?
                .ok_or_else(|| LoweringError("fold kernel yields unit".into()));
        }
        let lb = self.index_const(block, 0);
        let axis = self.index_const(block, ivs.len() as i64);
        let ub = if dims[0] == reussir_core::semi::ty::DYNAMIC_EXTENT {
            self.append(block, memref::dim(view, axis, loc))
        } else {
            self.index_const(block, dims[0] as i64)
        };
        let step = self.index_const(block, 1);
        let inner = Block::new(&[(Type::index(self.context), loc), (acc_ty, loc)]);
        {
            let iv = inner.argument(0).expect("loop induction variable").into();
            let carried = inner.argument(1).expect("loop-carried accumulator").into();
            let mut ivs2: Vec<Value<'c, '_>> = ivs.to_vec();
            ivs2.push(iv);
            let next = self.fold_nest(
                &inner,
                view,
                closure,
                kernel_ty,
                acc_ty,
                &dims[1..],
                ivs2,
                carried,
            )?;
            inner.append_operation(scf::r#yield(&[next], loc));
        }
        let region = Region::new();
        region.append_block(inner);
        let op = block.append_operation(
            reussir_backend::melior::dialect::ods::scf::r#for(
                self.context,
                &[acc_ty],
                lb,
                ub,
                step,
                &[acc],
                region,
                loc,
            )
            .into(),
        );
        Ok(op.result(0).expect("loop-carried result").into())
    }
}

/// The span from the first to the last arm body or guard under `tree`. It is
/// `None` when no body or guard under `tree` has a span.
fn arm_span(tree: &DecisionTree<'_>) -> Option<Span> {
    let cover = |a: Span, b: Span| Span {
        start: a.start.min(b.start),
        end: a.end.max(b.end),
    };
    match *tree {
        DecisionTree::Leaf { body, .. } => body.span,
        DecisionTree::Guard {
            guard,
            success,
            failure,
            ..
        } => [guard.span, arm_span(success), arm_span(failure)]
            .into_iter()
            .flatten()
            .reduce(cover),
        DecisionTree::Switch { cases, .. } => subtrees(&cases)
            .into_iter()
            .filter_map(arm_span)
            .reduce(cover),
        DecisionTree::Uncovered | DecisionTree::Unreachable => None,
    }
}
