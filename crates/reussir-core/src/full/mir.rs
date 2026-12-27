//! The Full *MIR*: the monomorphized, symbol-indexed mid-level IR.
//!
//! Where the Semi [`hir`](crate::semi::hir) keeps generics open and dispatches
//! calls by `(DefId, ty_args)`, the MIR is **fully ground and generics-erased**:
//! every call names its callee by an interned [`Symbol`] (the v0 mangled name),
//! no node carries type arguments, and no type contains a `Generic`/`Hole`.
//! Types survive only as ground [`Ty`] layout data on nodes, never as a dispatch
//! key. This is the representation the backend lowers from — `call @symbol` is a
//! direct read — and the one the ownership pass will thread its inc/dec/drop/
//! reuse operations through.
//!
//! The node tree is **arena-allocated and `Copy`**, like the type interner:
//! children are `&'tcx Expr` and lists are `&'tcx [Expr]` / `&'tcx [u32]`,
//! allocated through [`TyCtxt::alloc`](crate::semi::ty::TyCtxt::alloc). Produced
//! by [`crate::full::mono`], which *lowers* the Semi HIR into it (it is not the
//! HIR with ground types — it is a distinct tree).

use lasso::{Rodeo, Spur};
use reussir_syntax::kind::TokenKey;
use reussir_syntax::source::FileId;

use crate::literal::{FloatLit, Integer};
use crate::semi::const_eval::ConstValue;
use crate::semi::ctxt::{DefaultCap, TransformScript};
use crate::semi::hir::{ArithOp, CmpOp, ExprId, InlineMode, IntRange, VarId};
use crate::semi::ty::{Ty, TyKind};
use crate::surface::{Span, Visibility};
use crate::utils::string::StringToken;

// The textual MIR ser/de, as submodules of the IR they (de)serialize: the
// `pprint` serializer ([`print`]), the owned grammar AST ([`raw`]) the
// lalrpop [`grammar`] builds, and the re-intern pass ([`build`]).
pub mod build;
pub mod print;
pub mod raw;

// The lalrpop-generated parser (from `full/mir/grammar.lalrpop`), fed by the
// shared [`crate::ir_lex`] logos lexer.
lalrpop_util::lalrpop_mod!(
    #[allow(clippy::all, dead_code, unused_imports)]
    pub grammar,
    "/full/mir/grammar.rs"
);

/// An interned linker symbol (a v0 mangled name). `Copy`; resolve it to text via
/// [`Program::symbol`].
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub struct Symbol(pub Spur);

/// A path from a scrutinee to a sub-value: a sequence of field indices,
/// arena-allocated (the MIR counterpart of [`crate::semi::hir::PatVarRef`]).
pub type Path<'tcx> = &'tcx [u32];

/// The whole monomorphized program: ground functions, the ground record
/// instances their layouts need, and exported trampolines — all keyed by
/// [`Symbol`]. The owning [`Rodeo`] resolves those symbols back to text.
pub struct Program<'tcx> {
    pub drop_order: Option<crate::drop_order::DropOrder>,
    pub functions: Vec<Function<'tcx>>,
    pub records: Vec<RecordInstance<'tcx>>,
    pub trampolines: Vec<Trampoline>,
    pub string_literals: Vec<(StringToken, String)>,
    pub transform_scripts: Vec<TransformScript>,
    /// `#[ffi(import)]` function instances: the boundary wrapper texture and
    /// symbols alongside the (bodyless) native function of the same symbol.
    pub ffi_imports: Vec<FfiImport>,
    /// Standalone foreign textures with no owning function (the drop hooks of
    /// opaque record instances), anchored to a symbol for unit assignment.
    pub ffi_textures: Vec<FfiTexture>,
    /// Reussir-side rc glue exposed to foreign wrappers: per shared-record
    /// instance crossing the boundary, tiny acquire/release functions.
    pub ffi_rc_glue: Vec<FfiRcGlue<'tcx>>,
    /// Borrowed comparison entries exposed to foreign `Bridge<T>` wrappers.
    /// Each acquires both operands, then calls its ground semantic target.
    pub ffi_trait_glue: Vec<FfiTraitGlue<'tcx>>,
    /// Interner backing every [`Symbol`] in this program.
    pub symbols: Rodeo,
}

impl<'tcx> Program<'tcx> {
    /// Resolve an interned symbol to its mangled text.
    pub fn symbol(&self, sym: Symbol) -> &str {
        self.symbols.resolve(&sym.0)
    }

    /// Whether the program handles a built-in integer (`Nat` or `Int`) — in a
    /// signature, an expression, or a record it lays out — and so needs the
    /// rcgmp runtime when it is linked.
    pub fn uses_bigint(&self) -> bool {
        let in_records = self.records.iter().any(|record| match record.layout {
            RecordLayout::Compound(_, members) => members.iter().any(|m| contains_bigint(m.ty)),
            RecordLayout::Variant(variants) => variants
                .iter()
                .any(|v| v.fields.iter().any(|&ty| contains_bigint(ty))),
            RecordLayout::Opaque { .. } => false,
        });
        in_records
            || self.functions.iter().any(|function| {
                function.params.iter().any(|p| contains_bigint(p.ty))
                    || contains_bigint(function.return_ty)
                    || function.body.is_some_and(|body| {
                        let mut found = false;
                        for_each_expr(body, &mut |e| found |= contains_bigint(e.ty));
                        found
                    })
            })
    }
}

/// Whether `ty` is or structurally contains a built-in integer.
fn contains_bigint(ty: Ty<'_>) -> bool {
    match *ty.kind() {
        TyKind::BigInt(_) => true,
        TyKind::Record { args, .. } | TyKind::Tuple(args) | TyKind::Future(args) => {
            args.iter().any(|&a| contains_bigint(a))
        }
        TyKind::Closure { params, ret } => {
            params.iter().any(|&p| contains_bigint(p)) || contains_bigint(ret)
        }
        TyKind::Array { elem, .. }
        | TyKind::DevArray { elem, .. }
        | TyKind::Cell { elem, .. }
        | TyKind::Tensor { elem, .. }
        | TyKind::ConstSeq(elem)
        | TyKind::Nullable(elem)
        | TyKind::Arc(elem) => contains_bigint(elem),
        TyKind::Ptr { space, .. } => contains_bigint(space),
        TyKind::Int(_)
        | TyKind::Fp(_)
        | TyKind::Bool
        | TyKind::Str
        | TyKind::Char
        | TyKind::Unit
        | TyKind::Token
        | TyKind::DefaultPlacement
        | TyKind::GenericAddrSpace
        | TyKind::Simd { .. }
        | TyKind::Generic(_)
        | TyKind::Assoc { .. }
        | TyKind::Hole(_)
        | TyKind::Bottom => false,
    }
}

/// A monomorphized function: a ground signature and body under its v0 symbol.
#[derive(Clone, Debug)]
pub struct Function<'tcx> {
    pub symbol: Symbol,
    pub transform_anchor: bool,
    /// The mode of the `#[inline]` attribute, if the function has it. Each
    /// codegen unit that calls the function compiles its own copy
    /// (*agentic-note*: design-rri-inline-functions).
    pub inline: Option<InlineMode>,
    /// The function has the `#[cold]` attribute. Its calling convention is
    /// `preserve_most`, so each declaration of it must also have the attribute.
    pub cold: bool,
    pub visibility: Visibility,
    /// The function is private, but another package can use its symbol (see
    /// [`super::mono::mono_exports`]): it refers to a ground function across
    /// the link, or defines its own copy of a generic instance or an
    /// `#[inline]` function. In-memory only — computed by one traversal of
    /// the HIR bodies (elaborated or loaded from a textual dump), never
    /// serialized; a program re-entered from textual MIR has no generic
    /// bodies left to witness reachability and defaults to `false`.
    pub mono_exported: bool,
    pub is_regional: bool,
    pub is_kernel: bool,
    pub params: Vec<Param<'tcx>>,
    pub return_ty: Ty<'tcx>,
    /// `None` for a declared-but-undefined function.
    pub body: Option<&'tcx Expr<'tcx>>,
    /// The file the function's spans index in the compilation's source cache
    /// (drives per-function debug locations). Serialized in the textual MIR as
    /// `in <id>` against the dump's source-file table, so the association
    /// survives a dump/re-parse round trip.
    pub file: FileId,
    /// The span of the declaration in [`file`](Self::file), with its
    /// attributes. `None` for a function that the compiler makes. Serialized
    /// in the textual MIR after `in <id>`.
    pub span: Option<Span>,
}

/// A function parameter: source name, local variable, and ground type.
#[derive(Clone, Copy, Debug)]
pub struct Param<'tcx> {
    pub name: TokenKey,
    pub var: VarId,
    pub ty: Ty<'tcx>,
}

/// A ground record instance whose layout the backend materializes. Keyed by
/// [`Symbol`]; the [`layout`](Self::layout) carries the ground member types so a
/// program parsed from textual MIR is lowerable without re-consulting the
/// elaborator (the [`ty`](Self::ty) is the nominal record handle used to match a
/// record-typed value back to its instance).
#[derive(Clone, Copy, Debug)]
pub struct RecordInstance<'tcx> {
    pub symbol: Symbol,
    /// The nominal ground record type (`def` + args), capability-canonicalized.
    pub ty: Ty<'tcx>,
    /// The capability the record declares by default — selects the lowering
    /// (only `Value` records lower today; `Shared`/`Regional` await the rc work).
    pub default_cap: DefaultCap,
    /// `#[repr(fixed)]`: pin uniform max-arm box sizing for this variant instead
    /// of the default per-constructor sizing (`header + arm[k]`). Only ever set
    /// for enums; always `false` for compounds. Threaded through to the dialect
    /// variant record type's `fixed` flag.
    pub repr_fixed: bool,
    pub placement: Option<&'tcx str>,
    pub launch: Option<crate::launch::LaunchConfig>,
    /// The ground field layout.
    pub layout: RecordLayout<'tcx>,
}

/// A ground record's shape: a struct's ordered fields, an enum's variants, or
/// an opaque `#[ffi]` instance (a foreign rc box).
#[derive(Clone, Copy, Debug)]
pub enum RecordLayout<'tcx> {
    Compound(crate::surface::CtorForm, &'tcx [Member<'tcx>]),
    Variant(&'tcx [VariantDef<'tcx>]),
    /// An opaque `#[ffi]` record instance: the rendered Rust type name (the
    /// `ffi_object` identity string) and its drop-hook symbol.
    Opaque {
        rust_name: Symbol,
        drop_hook: Symbol,
    },
}

/// One compound field: its ground type and whether it is a mutable `[field]`
/// link (only regional records carry these).
#[derive(Clone, Copy, Debug)]
pub struct Member<'tcx> {
    pub ty: Ty<'tcx>,
    pub is_field: bool,
    /// The source field name for debug info. Tuple fields have no name.
    pub name: Option<Symbol>,
}

/// One enum variant: its source name, the mangled symbol of its payload record
/// (the enum path with the variant nested as a final segment — see
/// [`crate::full::mangle::Mangler::mangle_variant`]), and ordered field types.
/// The payload symbol is carried so a program rebuilt from textual MIR names the
/// per-case record identically without re-running the mangler.
#[derive(Clone, Copy, Debug)]
pub struct VariantDef<'tcx> {
    pub form: crate::surface::CtorForm<&'tcx [Symbol]>,
    pub name: Symbol,
    pub symbol: Symbol,
    pub fields: &'tcx [Ty<'tcx>],
}

impl VariantDef<'_> {
    pub fn field_name(&self, index: usize) -> Option<Symbol> {
        match self.form {
            crate::surface::CtorForm::Named(names) => names.get(index).copied(),
            _ => None,
        }
    }
}

/// A C-ABI trampoline. Export: `export` is the created boundary symbol and
/// `target` the internal function instance it unwraps into. Import: `export`
/// is the external boundary symbol and `target` the native (declared)
/// function whose definition the lowering materializes.
#[derive(Clone, Debug)]
pub struct Trampoline {
    pub export: Symbol,
    pub abi: String,
    pub target: Symbol,
    pub import: bool,
    /// The export's declaration site, which positions its debug subprogram;
    /// an import, synthesized rather than declared, has no span.
    pub span: Option<Span>,
    pub file: FileId,
}

/// An `#[ffi(import)]` function instance: `symbol` names the native function
/// (also present in [`Program::functions`], bodyless), `boundary` the
/// external Rust-side symbol, and `texture` the self-contained Rust source
/// defining `boundary`.
#[derive(Clone, Debug)]
pub struct FfiImport {
    pub release_bindings: Vec<Symbol>,
    pub symbol: Symbol,
    pub boundary: Symbol,
    pub texture: String,
}

/// A standalone foreign texture (an opaque record instance's drop hook),
/// emitted in `anchor`'s home codegen unit.
#[derive(Clone, Debug)]
pub struct FfiTexture {
    pub release_bindings: Vec<Symbol>,
    pub anchor: Symbol,
    pub texture: String,
}

/// Reussir-side rc glue for a shared record instance crossing the FFI
/// boundary: `acquire` increments and `release` decrements (running drop at
/// zero) the box of a value of type `ty`. Bound by the generated Rust
/// wrappers' `Clone`/`Drop` impls.
#[derive(Clone, Copy, Debug)]
pub struct FfiRcGlue<'tcx> {
    pub ty: Ty<'tcx>,
    pub acquire: Symbol,
    pub release: Symbol,
}

/// Reussir-side comparison glue for one shared record instance. Rust lends two
/// pointers, so lowering increments each exactly once before calling `target`,
/// whose ordinary Reussir signature consumes the resulting owned values and
/// returns the scalar `ret` ABI type.
#[derive(Clone, Copy, Debug)]
pub struct FfiTraitGlue<'tcx> {
    pub ty: Ty<'tcx>,
    pub ret: Ty<'tcx>,
    pub entry: Symbol,
    pub target: Symbol,
}

/// A monomorphized expression: a ground type, the structure, and a source span.
///
/// The [`id`](Self::id) is a per-program-unique **anchor** the ownership pass
/// keys its inc/dec/drop placement on (see [`crate::full::ownership`]); the MIR
/// itself stays immutable, so analyses record their results in side-tables keyed
/// by this id rather than rewriting the tree.
#[derive(Clone, Copy, Debug)]
pub struct Expr<'tcx> {
    pub id: ExprId,
    pub kind: ExprKind<'tcx>,
    pub ty: Ty<'tcx>,
    pub span: Option<Span>,
}

/// A monotonic source of fresh [`ExprId`]s, threaded through whichever pass
/// constructs MIR — monomorphization ([`crate::full::mono`]), textual re-intern
/// ([`mir::build`](self::build)), or the test-only builder. Centralizing id
/// assignment here is what makes "one expr, one stable anchor" hold regardless of
/// who built the tree; ids are *not* printed (they are regenerated
/// deterministically on parse), so they never enter the textual round-trip.
#[derive(Default)]
pub struct ExprIdGen {
    next: u32,
}

impl ExprIdGen {
    /// Hand out the next id. Post-order at the construction site (children are
    /// built before their parent), but the pass only relies on uniqueness.
    pub fn fresh(&mut self) -> ExprId {
        let id = ExprId(self.next);
        self.next += 1;
        id
    }
}

/// The closure form; see [`crate::semi::hir::ClosureExpr`] for the
/// captures-as-leading-inputs lowering convention, which the MIR preserves.
#[derive(Clone, Copy, Debug)]
pub struct ClosureExpr<'tcx> {
    pub captures: &'tcx [(VarId, Ty<'tcx>)],
    pub params: &'tcx [(VarId, Ty<'tcx>)],
    pub body: &'tcx Expr<'tcx>,
}

#[derive(Clone, Copy, Debug)]
pub enum ExprKind<'tcx> {
    Tuple(&'tcx [Expr<'tcx>]),
    While {
        state: VarId,
        initial: &'tcx Expr<'tcx>,
        condition: &'tcx Expr<'tcx>,
        body: &'tcx Expr<'tcx>,
    },
    GlobalStr(StringToken),
    /// A Unicode scalar value, stored as its 32-bit code point.
    ConstChar(u32),
    /// An integer literal, arbitrary-precision (arena-allocated to keep the
    /// node `Copy`); range-checked against its ground type at
    /// monomorphization and emitted at full width by codegen.
    ConstInt(&'tcx Integer),
    /// A floating-point literal, still the *exact* decimal value: codegen
    /// performs the single correctly-rounded conversion to the ground format.
    ConstFloat(&'tcx FloatLit),
    ConstBool(bool),
    /// A `ConstSeq<T>` constant; codegen emits its elements as an immutable
    /// global.
    ConstSeq(&'tcx [ConstValue<'tcx>]),
    Var(VarId),
    Negate(&'tcx Expr<'tcx>),
    Not(&'tcx Expr<'tcx>),
    Arith(&'tcx Expr<'tcx>, ArithOp, &'tcx Expr<'tcx>),
    Cmp(&'tcx Expr<'tcx>, CmpOp, &'tcx Expr<'tcx>),
    Cast(&'tcx Expr<'tcx>, Ty<'tcx>),
    /// Mirrors [`crate::semi::hir::ExprKind::TypeOffset`].
    TypeOffset(Ty<'tcx>),
    If(&'tcx Expr<'tcx>, &'tcx Expr<'tcx>, &'tcx Expr<'tcx>),
    /// A `region-run` body; its result has been frozen to a rigid capability.
    RegionRun(&'tcx Expr<'tcx>),
    /// A nested field projection (a path of field indices).
    Proj(&'tcx Expr<'tcx>, Path<'tcx>),
    /// Assign `src` into field `field` of the flex record `dst`.
    Assign(&'tcx Expr<'tcx>, u32, &'tcx Expr<'tcx>),
    Let {
        var: VarId,
        name: TokenKey,
        value: &'tcx Expr<'tcx>,
    },
    Seq(&'tcx [Expr<'tcx>]),
    /// A direct call to a ground function instance, by interned symbol.
    Launch {
        callee: Symbol,
        args: &'tcx [Expr<'tcx>],
    },
    Call {
        callee: Symbol,
        args: &'tcx [Expr<'tcx>],
        regional: bool,
    },
    /// A struct (compound) constructor for a ground record instance.
    Ctor {
        record: Symbol,
        args: &'tcx [Expr<'tcx>],
    },
    /// An enum variant constructor for a ground record instance.
    Variant {
        record: Symbol,
        variant: usize,
        args: &'tcx [Expr<'tcx>],
    },
    /// `Nullable::NonNull(e)` (Some) or `Nullable::Null` (None).
    NullableCall(Option<&'tcx Expr<'tcx>>),
    /// A `core::intrinsic::<family>::<fn>` call (see [`crate::intrinsic`]).
    Intrinsic {
        op: crate::intrinsic::IntrinsicOp,
        args: &'tcx [Expr<'tcx>],
    },
    Closure(ClosureExpr<'tcx>),
    /// Isolated kernel computation. Captures are explicit; params is empty.
    Async(ClosureExpr<'tcx>),
    ClosureCall {
        target: &'tcx Expr<'tcx>,
        args: &'tcx [Expr<'tcx>],
    },
    /// A built-in operation on a statically shaped array, mirroring
    /// [`crate::semi::hir::ExprKind::ArrayOp`]: the resolved op and its value
    /// operands. `Tabulate`/`Fold` carry their kernel as an ordinary
    /// closure-typed operand (the last one).
    ArrayOp {
        op: crate::intrinsic::ArrayFn,
        args: &'tcx [Expr<'tcx>],
    },
    /// A built-in operation on a transient tensor, mirroring
    /// [`crate::semi::hir::ExprKind::TensorOp`].
    TensorOp {
        op: crate::intrinsic::TensorFn,
        args: &'tcx [Expr<'tcx>],
    },
    Match(&'tcx Expr<'tcx>, DecisionTree<'tcx>),
    /// Error-recovery placeholder.
    Poison,
}

/// A pattern binding: a local variable bound to a scrutinee [`Path`].
pub type Binding<'tcx> = (VarId, Path<'tcx>);

/// A compiled pattern match, mirroring [`crate::semi::hir::DecisionTree`] but
/// arena-allocated over MIR expressions.
#[derive(Clone, Copy, Debug)]
pub enum DecisionTree<'tcx> {
    Uncovered,
    Unreachable,
    Leaf {
        body: &'tcx Expr<'tcx>,
        bindings: &'tcx [Binding<'tcx>],
    },
    Guard {
        bindings: &'tcx [Binding<'tcx>],
        guard: &'tcx Expr<'tcx>,
        success: &'tcx DecisionTree<'tcx>,
        failure: &'tcx DecisionTree<'tcx>,
    },
    Switch {
        scrutinee: Path<'tcx>,
        cases: SwitchCases<'tcx>,
    },
}

#[derive(Clone, Copy, Debug)]
pub enum SwitchCases<'tcx> {
    /// See [`crate::semi::hir::SwitchCases::Int`].
    Int {
        cases: &'tcx [(&'tcx Integer, DecisionTree<'tcx>)],
        ranges: &'tcx [(IntRange<'tcx>, DecisionTree<'tcx>)],
        default: &'tcx DecisionTree<'tcx>,
    },
    Bool {
        if_true: &'tcx DecisionTree<'tcx>,
        if_false: &'tcx DecisionTree<'tcx>,
    },
    Char {
        cases: &'tcx [(u32, DecisionTree<'tcx>)],
        default: &'tcx DecisionTree<'tcx>,
    },
    Ctor(&'tcx [DecisionTree<'tcx>]),
    String {
        cases: &'tcx [(StringToken, DecisionTree<'tcx>)],
        default: &'tcx DecisionTree<'tcx>,
    },
    Nullable {
        non_null: &'tcx DecisionTree<'tcx>,
        null: &'tcx DecisionTree<'tcx>,
    },
}

/// Visit all expressions, including closure bodies and decision-tree guards.
pub fn for_each_expr<'e, 'tcx>(expr: &'e Expr<'tcx>, f: &mut impl FnMut(&'e Expr<'tcx>)) {
    use ExprKind::*;
    f(expr);
    match expr.kind {
        Tuple(es)
        | Seq(es)
        | Launch { args: es, .. }
        | Call { args: es, .. }
        | Ctor { args: es, .. }
        | Variant { args: es, .. }
        | Intrinsic { args: es, .. }
        | ArrayOp { args: es, .. }
        | TensorOp { args: es, .. } => {
            for e in es {
                for_each_expr(e, f);
            }
        }
        Negate(e) | Not(e) | Cast(e, _) | RegionRun(e) | Proj(e, _) | Let { value: e, .. } => {
            for_each_expr(e, f)
        }
        Arith(a, _, b) | Cmp(a, _, b) | Assign(a, _, b) => {
            for_each_expr(a, f);
            for_each_expr(b, f);
        }
        If(a, b, c) => {
            for_each_expr(a, f);
            for_each_expr(b, f);
            for_each_expr(c, f);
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
        NullableCall(Some(e)) => for_each_expr(e, f),
        Closure(c) | Async(c) => for_each_expr(c.body, f),
        ClosureCall { target, args } => {
            for_each_expr(target, f);
            for e in args {
                for_each_expr(e, f);
            }
        }
        Match(e, tree) => {
            for_each_expr(e, f);
            for_each_tree_expr(&tree, f);
        }
        GlobalStr(_) | ConstChar(_) | ConstInt(_) | ConstFloat(_) | ConstBool(_) | ConstSeq(_)
        | TypeOffset(_) | Var(_) | NullableCall(None) | Poison => {}
    }
}

/// The type of `var` if the node `expr` names it, in a use or a closure capture.
fn named_var_ty<'tcx>(expr: &Expr<'tcx>, var: VarId) -> Option<Ty<'tcx>> {
    match expr.kind {
        ExprKind::Var(v) => (v == var).then_some(expr.ty),
        ExprKind::Closure(c) | ExprKind::Async(c) => c
            .captures
            .iter()
            .find_map(|&(v, ty)| (v == var).then_some(ty)),
        _ => None,
    }
}

/// The type of `var` where it occurs in `expr`, a closure capture included.
pub fn var_ty<'tcx>(expr: &Expr<'tcx>, var: VarId) -> Option<Ty<'tcx>> {
    let mut ty = None;
    for_each_expr(expr, &mut |e| ty = ty.or_else(|| named_var_ty(e, var)));
    ty
}

/// The type of `var` where it occurs in an arm body or guard of `tree`.
pub fn tree_var_ty<'tcx>(tree: &DecisionTree<'tcx>, var: VarId) -> Option<Ty<'tcx>> {
    let mut ty = None;
    for_each_tree_expr(tree, &mut |e| ty = ty.or_else(|| named_var_ty(e, var)));
    ty
}

/// Whether `var` occurs in `expr`, a closure capture included.
pub fn uses_var(expr: &Expr<'_>, var: VarId) -> bool {
    var_ty(expr, var).is_some()
}

/// Whether `var` occurs in an arm body or guard of `tree`.
pub fn tree_uses_var(tree: &DecisionTree<'_>, var: VarId) -> bool {
    tree_var_ty(tree, var).is_some()
}

fn for_each_tree_expr<'e, 'tcx>(tree: &DecisionTree<'tcx>, f: &mut impl FnMut(&'e Expr<'tcx>))
where
    'tcx: 'e,
{
    match *tree {
        DecisionTree::Leaf { body, .. } => for_each_expr(body, f),
        DecisionTree::Guard {
            guard,
            success,
            failure,
            ..
        } => {
            for_each_expr(guard, f);
            for_each_tree_expr(success, f);
            for_each_tree_expr(failure, f);
        }
        DecisionTree::Switch { cases, .. } => match cases {
            SwitchCases::Int {
                cases,
                ranges,
                default,
            } => {
                for (_, t) in cases {
                    for_each_tree_expr(t, f);
                }
                for (_, t) in ranges {
                    for_each_tree_expr(t, f);
                }
                for_each_tree_expr(default, f);
            }
            SwitchCases::Char { cases, default } => {
                for (_, t) in cases {
                    for_each_tree_expr(t, f);
                }
                for_each_tree_expr(default, f);
            }
            SwitchCases::String { cases, default } => {
                for (_, t) in cases {
                    for_each_tree_expr(t, f);
                }
                for_each_tree_expr(default, f);
            }
            SwitchCases::Bool { if_true, if_false } => {
                for_each_tree_expr(if_true, f);
                for_each_tree_expr(if_false, f);
            }
            SwitchCases::Nullable { non_null, null } => {
                for_each_tree_expr(non_null, f);
                for_each_tree_expr(null, f);
            }
            SwitchCases::Ctor(cases) => {
                for t in cases {
                    for_each_tree_expr(t, f);
                }
            }
        },
        DecisionTree::Uncovered | DecisionTree::Unreachable => {}
    }
}
