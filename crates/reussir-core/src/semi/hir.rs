//! The Semi HIR: a typed, still-polymorphic intermediate representation.
//!
//! Every [`Expr`] carries its [`Ty`], which may contain generics or holes.
//! Pattern matches are compiled to a [`DecisionTree`].

use crate::ir::{IrFoldable, IrVisitable};
use reussir_syntax::kind::{Resolver, TokenKey};
use reussir_syntax::source::FileId;
use serde::{Deserialize, Serialize};

use crate::literal::{FloatLit, Integer};
use crate::semi::const_eval::ConstValue;
use crate::semi::resolve::DefTable;
use crate::semi::traits::def::{MethodSig, ReceiverForm};
use crate::semi::traits::{
    AssocConstDef, AssocTyDef, ImplDef, ImplId, Obligation, TraitDb, TraitDef, TraitId, TraitRef,
};
use crate::semi::ty::{DefId, GenericId, Ty, TyCtxt};
use crate::surface::Span;
use crate::utils::string::StringToken;

// The textual HIR ser/de, as submodules of the IR they (de)serialize: the
// `pprint` serializer ([`print`]), the owned grammar AST ([`raw`]) the lalrpop
// [`grammar`] builds, and the re-intern pass ([`build`]).
pub mod build;
pub mod interface;
pub mod print;
pub mod raw;

// The lalrpop-generated parser (from `semi/hir/grammar.lalrpop`), fed by the
// shared [`crate::ir_lex`] logos lexer.
lalrpop_util::lalrpop_mod!(
    #[allow(clippy::all, dead_code, unused_imports)]
    pub grammar,
    "/semi/hir/grammar.rs"
);

/// How calls to a function marked `#[inline]` are compiled. In both modes, each
/// codegen unit that calls the function compiles its own copy of the body
/// (*agentic-note*: design-rri-inline-functions).
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub enum InlineMode {
    /// `#[inline]` or `#[inline(normal)]`: LLVM decides whether to inline a
    /// call.
    Normal,
    /// `#[inline(substitution)]`: the lowering to MLIR replaces a call with the
    /// body. The arguments are still evaluated one time, before the body. A call
    /// that has no such form, for example a recursive one, stays.
    Substitution,
}

impl InlineMode {
    /// The name of the mode in the attribute.
    pub fn as_str(self) -> &'static str {
        match self {
            InlineMode::Normal => "normal",
            InlineMode::Substitution => "substitution",
        }
    }

    pub fn from_name(name: &str) -> Option<Self> {
        [InlineMode::Normal, InlineMode::Substitution]
            .into_iter()
            .find(|mode| mode.as_str() == name)
    }
}

/// The qualified path of a bound's trait in the textual HIR/.rri, as owned
/// segments — structural, so consumers resolve by segment rather than
/// re-splitting a joined string.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct BoundPath {
    pub segments: Vec<String>,
}

impl BoundPath {
    /// The trait's own name — the last segment.
    pub fn basename(&self) -> &str {
        self.segments.last().expect("a bound path is never empty")
    }
}

impl std::fmt::Display for BoundPath {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.segments.join("::"))
    }
}

/// One bound on a generic binder (`$0 (T): Num + Sync`) as it round-trips
/// through the textual HIR and `.rri`. An enum so future bound kinds
/// (capability bounds, …) extend it structurally; the only kind today is a
/// trait named by qualified path.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Bound {
    Trait(BoundPath),
}

impl Bound {
    /// The trait path for resolution; every current bound kind carries one.
    pub fn trait_path(&self) -> &BoundPath {
        match self {
            Bound::Trait(path) => path,
        }
    }
}

impl std::fmt::Display for Bound {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Bound::Trait(path) => path.fmt(f),
        }
    }
}

/// A local variable, unique within a function body.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub struct VarId(pub u32);

/// A unique id for an expression node (used by later phases for keying).
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub struct ExprId(pub u32);

/// Arithmetic / boolean / bitwise binary operators.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum ArithOp {
    Add,
    Sub,
    Mul,
    Div,
    Mod,
    And,
    Or,
    BitAnd,
    BitOr,
    BitXor,
    Shl,
    Shr,
}

/// Comparison operators (all produce `bool`).
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum CmpOp {
    Lt,
    Gt,
    Le,
    Ge,
    Eq,
    Ne,
}

/// A type-checked expression.
#[derive(Clone, Debug, IrFoldable, IrVisitable)]
#[visit(expr)]
pub struct Expr<'tcx> {
    pub kind: ExprKind<'tcx>,
    pub ty: Ty<'tcx>,
    #[visit(skip)]
    pub span: Option<Span>,
    #[visit(skip)]
    pub id: ExprId,
}

/// The closure form: captured variables, parameters, and the body.
///
/// Lowering convention (load-bearing): the runtime closure has no separate
/// capture environment. Captures and parameters share a single input list with
/// the captures as the *leading* inputs, so a closure lowers to a value of
/// closure type over `(captures ++ params) -> ret`. Each captured value is then
/// supplied with one `closure.apply` at construction time, leaving a
/// user-visible closure of type `(params) -> ret`. The order of `captures` is
/// therefore significant and must be preserved through monomorphization and
/// lowering.
#[derive(Clone, Debug, IrFoldable, IrVisitable)]
pub struct ClosureExpr<'tcx> {
    pub captures: Vec<(VarId, Ty<'tcx>)>,
    pub params: Vec<(VarId, Ty<'tcx>)>,
    pub body: Box<Expr<'tcx>>,
}

#[derive(Clone, Debug, IrFoldable, IrVisitable)]
#[visit(expr_kind)]
pub enum ExprKind<'tcx> {
    Tuple(Vec<Expr<'tcx>>),
    /// The state is owned by the loop, borrowed by condition, and consumed by body.
    While {
        #[visit(skip)]
        state: VarId,
        initial: Box<Expr<'tcx>>,
        condition: Box<Expr<'tcx>>,
        body: Box<Expr<'tcx>>,
    },
    /// An interned string literal.
    GlobalStr(StringToken),
    /// A Unicode scalar value, stored as its 32-bit code point.
    ConstChar(#[visit(skip)] u32),
    /// An integer literal (its type is a `Num`-bounded hole until solved).
    /// Arbitrary-precision: range-checked against its ground type at
    /// monomorphization, never truncated before.
    ConstInt(#[visit(skip)] &'tcx Integer),
    /// A floating-point literal, exact ([`crate::literal::FloatLit`]): rounded
    /// to its ground format only in codegen.
    ConstFloat(#[visit(skip)] &'tcx FloatLit),
    ConstBool(#[visit(skip)] bool),
    /// A `ConstSeq<T>` constant: its elements, each a constant of `T` (see
    /// [`crate::semi::const_eval`]).
    ConstSeq(&'tcx [ConstValue<'tcx>]),
    Negate(Box<Expr<'tcx>>),
    Not(Box<Expr<'tcx>>),
    Arith(Box<Expr<'tcx>>, #[visit(skip)] ArithOp, Box<Expr<'tcx>>),
    Cmp(Box<Expr<'tcx>>, #[visit(skip)] CmpOp, Box<Expr<'tcx>>),
    Cast(Box<Expr<'tcx>>, Ty<'tcx>),
    /// The distance in bytes between two consecutive values of the type in
    /// memory, as an integer of the node's own type.
    TypeOffset(Ty<'tcx>),
    If(Box<Expr<'tcx>>, Box<Expr<'tcx>>, Box<Expr<'tcx>>),
    Var(#[visit(skip)] VarId),
    /// A `region-run` body; the result has been frozen to a rigid capability.
    RegionRun(Box<Expr<'tcx>>),
    /// A nested field projection (a path of field indices).
    Proj(Box<Expr<'tcx>>, #[visit(skip)] Vec<u32>),
    Match(Box<Expr<'tcx>>, DecisionTree<'tcx>),
    /// Assign `src` into field `field` of the flex record `dst`.
    Assign(Box<Expr<'tcx>>, #[visit(skip)] u32, Box<Expr<'tcx>>),
    Let {
        #[visit(skip)]
        var: VarId,
        #[visit(skip)]
        name: TokenKey,
        #[visit(skip)]
        span: Option<Span>,
        value: Box<Expr<'tcx>>,
    },
    Seq(Vec<Expr<'tcx>>),
    /// A host launch. Arguments retain their DevArray/product host types;
    /// the result's placement determines the output descriptor and device order.
    Launch {
        target: DefId,
        ty_args: Vec<Ty<'tcx>>,
        args: Vec<Expr<'tcx>>,
    },
    /// A direct function call with (possibly hole) type arguments.
    FuncCall {
        target: DefId,
        ty_args: Vec<Ty<'tcx>>,
        args: Vec<Expr<'tcx>>,
        #[visit(skip)]
        regional: bool,
    },
    /// A trait-method call whose receiver is a bare in-scope generic, so the
    /// impl is unknowable until monomorphization grounds `Self` and selects
    /// it. A call with any *ground-headed* receiver is resolved at check
    /// time to the unique impl's method as an ordinary [`ExprKind::FuncCall`] —
    /// coherence guarantees the choice — so this variant never reaches
    /// codegen; monomorphization rewrites it.
    TraitCall {
        /// The trait's path-keyed identity (stable across serialization,
        /// unlike the session-dense `TraitId`).
        trait_def: DefId,
        /// Index into the trait's method table (= the impl's method order).
        #[visit(skip)]
        method: u32,
        /// `[Self] ++ trait args ++ the method's own generics`.
        ty_args: Vec<Ty<'tcx>>,
        /// The receiver first, then the remaining arguments.
        args: Vec<Expr<'tcx>>,
    },
    /// An associated const named through its self type — `Type::NAME`, or
    /// `T::NAME` for a generic bounded by the declaring trait. Like an
    /// associated function's [`ExprKind::TraitCall`], one deferred form
    /// covers both: monomorphization grounds `Self`, selects the impl, and
    /// replaces the node by the const's value.
    TraitConst {
        /// The declaring trait's path-keyed identity.
        trait_def: DefId,
        #[visit(skip)]
        name: TokenKey,
        /// `[Self] ++ trait args`.
        ty_args: Vec<Ty<'tcx>>,
    },
    /// A struct (compound) constructor call.
    CompoundCall {
        target: DefId,
        ty_args: Vec<Ty<'tcx>>,
        args: Vec<Expr<'tcx>>,
    },
    /// An enum variant constructor call.
    VariantCall {
        target: DefId,
        ty_args: Vec<Ty<'tcx>>,
        #[visit(skip)]
        variant: usize,
        args: Vec<Expr<'tcx>>,
    },
    /// `Nullable::NonNull(e)` (Some) or `Nullable::Null` (None).
    NullableCall(Option<Box<Expr<'tcx>>>),
    /// A `core::intrinsic::<family>::<fn>` call: the resolved op (family + its
    /// immediates) and the value operands (the node's own type is the result).
    Intrinsic {
        #[visit(skip)]
        op: crate::intrinsic::IntrinsicOp,
        args: Vec<Expr<'tcx>>,
    },
    Closure(ClosureExpr<'tcx>),
    /// Isolated kernel computation. Captures are explicit; params is empty.
    Async(ClosureExpr<'tcx>),
    ClosureCall {
        target: Box<Expr<'tcx>>,
        args: Vec<Expr<'tcx>>,
    },
    /// A built-in operation on a statically shaped array (issue #344): the
    /// resolved op and its value operands (see [`crate::intrinsic::ArrayFn`]
    /// for each op's operand list). `Tabulate`/`Fold` take their kernel as an
    /// ordinary closure-typed operand (the last one); the optimizer inlines a
    /// literal lambda into the loop nest (loop-carried beta reduction).
    ArrayOp {
        #[visit(skip)]
        op: crate::intrinsic::ArrayFn,
        args: Vec<Expr<'tcx>>,
    },
    /// A built-in operation on a transient tensor
    /// (*agentic-note*: design-tensor-kernels): the resolved op and its value
    /// operands (see [`crate::intrinsic::TensorFn`]).
    TensorOp {
        #[visit(skip)]
        op: crate::intrinsic::TensorFn,
        args: Vec<Expr<'tcx>>,
    },
    /// Error-recovery placeholder.
    Poison,
}

impl<'tcx> ExprKind<'tcx> {
    /// The type arguments of a call, a constructor or an associated constant.
    pub fn ty_args(&self) -> &[Ty<'tcx>] {
        match self {
            ExprKind::Launch { ty_args, .. }
            | ExprKind::FuncCall { ty_args, .. }
            | ExprKind::TraitCall { ty_args, .. }
            | ExprKind::TraitConst { ty_args, .. }
            | ExprKind::CompoundCall { ty_args, .. }
            | ExprKind::VariantCall { ty_args, .. } => ty_args,
            _ => &[],
        }
    }
}

// ===== decision trees (compiled pattern matches) =====

/// A path from the scrutinee to a sub-value: a sequence of field indices.
#[derive(Clone, Debug, PartialEq, Eq, Default)]
pub struct PatVarRef(pub Vec<u32>);

/// A compiled pattern match.
#[derive(Clone, Debug, IrFoldable, IrVisitable)]
pub enum DecisionTree<'tcx> {
    /// Non-exhaustive: no arm covers some input.
    Uncovered,
    /// Unreachable arm.
    Unreachable,
    /// A matched arm body, with pattern bindings mapped to scrutinee paths.
    Leaf {
        body: Box<Expr<'tcx>>,
        #[visit(skip)]
        bindings: Vec<(VarId, PatVarRef)>,
    },
    /// A guard: take `success` if `guard` holds, else `failure`.
    Guard {
        #[visit(skip)]
        bindings: Vec<(VarId, PatVarRef)>,
        guard: Box<Expr<'tcx>>,
        success: Box<DecisionTree<'tcx>>,
        failure: Box<DecisionTree<'tcx>>,
    },
    /// Switch on the value at `scrutinee`.
    Switch {
        #[visit(skip)]
        scrutinee: PatVarRef,
        cases: SwitchCases<'tcx>,
    },
}

/// A range arm of an integer switch, selecting the values at least or at most
/// its bound.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum IntRange<'tcx> {
    AtLeast(&'tcx Integer),
    AtMost(&'tcx Integer),
}

#[derive(Clone, Debug, IrFoldable, IrVisitable)]
pub enum SwitchCases<'tcx> {
    /// The value's key in `cases`, else the first of `ranges` that selects it,
    /// else `default`. A range arm may select keys of `cases` or values of an
    /// earlier range; only switches on `Nat` and `Int` have range arms.
    Int {
        cases: Vec<(&'tcx Integer, DecisionTree<'tcx>)>,
        ranges: Vec<(IntRange<'tcx>, DecisionTree<'tcx>)>,
        default: Box<DecisionTree<'tcx>>,
    },
    Bool {
        if_true: Box<DecisionTree<'tcx>>,
        if_false: Box<DecisionTree<'tcx>>,
    },
    Char {
        cases: Vec<(u32, DecisionTree<'tcx>)>,
        default: Box<DecisionTree<'tcx>>,
    },
    /// One sub-tree per variant index of the scrutinee's enum.
    Ctor(Vec<DecisionTree<'tcx>>),
    String {
        cases: Vec<(StringToken, DecisionTree<'tcx>)>,
        default: Box<DecisionTree<'tcx>>,
    },
    Nullable {
        non_null: Box<DecisionTree<'tcx>>,
        null: Box<DecisionTree<'tcx>>,
    },
}

impl<'tcx> SwitchCases<'tcx> {
    /// The trees of the cases, and then the tree for all other values.
    pub fn trees(&self) -> Vec<&DecisionTree<'tcx>> {
        match self {
            Self::Int {
                cases,
                ranges,
                default,
            } => {
                let cases = cases.iter().map(|(_, tree)| tree);
                let ranges = ranges.iter().map(|(_, tree)| tree);
                cases.chain(ranges).chain([&**default]).collect()
            }
            Self::Bool { if_true, if_false } => vec![if_true, if_false],
            Self::Char { cases, default } => {
                let cases = cases.iter().map(|(_, tree)| tree);
                cases.chain([&**default]).collect()
            }
            Self::Ctor(trees) => trees.iter().collect(),
            Self::String { cases, default } => {
                let cases = cases.iter().map(|(_, tree)| tree);
                cases.chain([&**default]).collect()
            }
            Self::Nullable { non_null, null } => vec![non_null, null],
        }
    }
}

/// A trait item in print-ready form: paths and names pre-rendered. Both the
/// elaborator (from its `TraitDb`, via [`trait_texts`]) and the HIR-text
/// parser produce this shape, so one printer serves emission and the
/// parse-side round trip; the extern reload resolves it back into a session
/// `TraitDb`.
///
/// [`trait_texts`]: crate::semi::hir::trait_texts
#[derive(Clone, Debug, IrFoldable, IrVisitable)]
pub struct TraitText<'tcx> {
    /// The trait's def — identity for interface filtering and reload; not
    /// itself printed (the path is).
    pub def: DefId,
    #[visit(skip)]
    pub is_pub: bool,
    /// `#[sealed]`: no user impls; serialized so a consumer session
    /// enforces the same rule.
    #[visit(skip)]
    pub sealed: bool,
    #[visit(skip)]
    pub path: String,
    /// Binders; `[0]` is the implicit `Self`. Names are display-only.
    pub generics: Vec<(GenericId, Option<String>)>,
    /// Super-references: rendered path + full args (`args[0]` = `Self`).
    pub supers: Vec<(String, Vec<Ty<'tcx>>)>,
    pub types: Vec<TraitTypeText<'tcx>>,
    pub consts: Vec<TraitConstText<'tcx>>,
    pub methods: Vec<TraitMethodText<'tcx>>,
    #[visit(skip)]
    pub file: FileId,
    #[visit(skip)]
    pub span: Option<Span>,
}

/// An associated type declaration in print-ready form.
#[derive(Clone, Debug, IrFoldable, IrVisitable)]
pub struct TraitTypeText<'tcx> {
    #[visit(skip)]
    pub name: String,
    pub default: Option<Ty<'tcx>>,
    #[visit(skip)]
    pub span: Option<Span>,
}

/// An associated const declaration in print-ready form.
#[derive(Clone, Debug, IrFoldable, IrVisitable)]
pub struct TraitConstText<'tcx> {
    #[visit(skip)]
    pub name: String,
    pub ty: Ty<'tcx>,
    pub default: Option<crate::semi::const_eval::ConstValue<'tcx>>,
    #[visit(skip)]
    pub span: Option<Span>,
}

/// A trait method signature in print-ready form (receiver at `params[0]`).
#[derive(Clone, Debug, IrFoldable, IrVisitable)]
pub struct TraitMethodText<'tcx> {
    #[visit(skip)]
    pub regional: bool,
    #[visit(skip)]
    pub kernel: bool,
    #[visit(skip)]
    pub name: String,
    pub generics: Vec<(GenericId, Option<String>)>,
    /// `None` is an associated function (no receiver).
    #[visit(skip)]
    pub receiver: Option<ReceiverForm>,
    pub params: Vec<Ty<'tcx>>,
    pub ret: Ty<'tcx>,
    #[visit(skip)]
    pub span: Option<Span>,
}

/// An impl item in print-ready form: trait path + full args
/// (`args[0]` = the self type), the associated types the impl binds and the
/// associated const values it defines, by name in trait order, and method
/// paths in trait-method order.
#[derive(Clone, Debug, IrFoldable, IrVisitable)]
pub struct ImplText<'tcx> {
    /// The implemented trait's def (identity only, like [`TraitText::def`]).
    pub trait_def: DefId,
    pub generics: Vec<(GenericId, Option<String>)>,
    #[visit(skip)]
    pub trait_path: String,
    pub args: Vec<Ty<'tcx>>,
    pub types: Vec<(String, Ty<'tcx>)>,
    pub consts: Vec<(String, crate::semi::const_eval::ConstValue<'tcx>)>,
    #[visit(skip)]
    pub methods: Vec<String>,
    #[visit(skip)]
    pub file: FileId,
    #[visit(skip)]
    pub span: Option<Span>,
}

/// The names to which the text form of a trait or an impl refers.
pub(in crate::semi) trait TraitNames {
    fn key(&mut self, name: &str) -> TokenKey;
    fn trait_id(&mut self, path: &str) -> Option<TraitId>;
    fn function(&mut self, path: &str) -> Option<DefId>;
    /// The bounds of a type parameter.
    fn bounds(&mut self, generic: GenericId) -> Vec<TraitId>;

    fn binder(&mut self, generics: &[(GenericId, Option<String>)]) -> Vec<(TokenKey, GenericId)> {
        let named = generics.iter();
        named
            .map(|(id, name)| (self.key(name.as_deref().unwrap_or("_")), *id))
            .collect()
    }
}

impl<'tcx> TraitText<'tcx> {
    /// The reverse of [`trait_texts`]. The result does not have a super-trait that
    /// `names` does not find.
    pub(in crate::semi) fn to_def(
        &self,
        id: TraitId,
        names: &mut impl TraitNames,
    ) -> TraitDef<'tcx> {
        let binder = names.binder(&self.generics);
        let (&(_, self_param), params) = binder
            .split_first()
            .expect("trait binders carry `Self` first");
        let supers = self.supers.iter().filter_map(|(path, args)| {
            Some(TraitRef {
                trait_id: names.trait_id(path)?,
                args: args.clone(),
            })
        });
        TraitDef {
            id,
            def: self.def,
            visibility: match self.is_pub {
                true => crate::surface::Visibility::Public,
                false => crate::surface::Visibility::Private,
            },
            sealed: self.sealed,
            self_param,
            params: params.to_vec(),
            supertraits: supers.collect(),
            methods: (self.methods.iter())
                .map(|m| MethodSig {
                    name: names.key(&m.name),
                    generics: names.binder(&m.generics),
                    receiver: m.receiver,
                    params: m.params.clone(),
                    ret: m.ret,
                    is_regional: m.regional,
                    is_kernel: m.kernel,
                    span: m.span,
                })
                .collect(),
            assoc_tys: (self.types.iter())
                .map(|a| AssocTyDef {
                    name: names.key(&a.name),
                    default: a.default,
                    span: a.span,
                })
                .collect(),
            assoc_consts: (self.consts.iter())
                .map(|c| AssocConstDef {
                    name: names.key(&c.name),
                    ty: c.ty,
                    default: c.default.clone(),
                    span: c.span,
                })
                .collect(),
            span: self.span,
            file: self.file,
        }
    }
}

impl<'tcx> ImplText<'tcx> {
    /// The reverse of [`trait_texts`]. `trait_def` is `None` for a trait without
    /// members.
    pub(in crate::semi) fn to_def(
        &self,
        tcx: &TyCtxt<'tcx>,
        id: ImplId,
        trait_id: TraitId,
        trait_def: Option<&TraitDef<'tcx>>,
        names: &mut impl TraitNames,
    ) -> Result<ImplDef<'tcx>, String> {
        let (consts, types): (&[_], &[_]) = match trait_def {
            Some(def) => (&def.assoc_consts, &def.assoc_tys),
            None => (&[], &[]),
        };
        let assoc_consts = self
            .assoc_consts_in_order(consts, |name| names.key(name))
            .ok_or("an associated constant of the trait has no value")?;
        let assoc_tys = self
            .assoc_tys_in_order(types, |name| names.key(name))
            .ok_or("an associated type of the trait has no type")?;
        let methods = self.methods.iter();
        let methods = methods.filter_map(|path| names.function(path)).collect();
        let bounds = self.generics.iter().flat_map(|&(generic, _)| {
            let bounds = names.bounds(generic).into_iter();
            bounds.map(move |bound| (bound, generic))
        });
        Ok(ImplDef {
            id,
            generics: self.generics.iter().map(|&(generic, _)| generic).collect(),
            trait_ref: TraitRef {
                trait_id,
                args: self.args.clone(),
            },
            self_ty: self.args[0],
            where_clauses: bounds
                .map(|(trait_id, generic)| {
                    Obligation::Trait(TraitRef {
                        trait_id,
                        args: vec![tcx.mk_generic(generic)],
                    })
                })
                .collect(),
            methods,
            assoc_consts,
            assoc_tys,
            span: self.span,
            file: self.file,
        })
    }

    /// The const values in the order of the trait's declarations `decls`,
    /// matched by name (`key` interns a name in the session's key space),
    /// as [`ImplDef::assoc_consts`] stores them: `None` where the impl omits
    /// a const with a default value. `None` overall when a declared const
    /// without a default value has no value here.
    pub fn assoc_consts_in_order(
        &self,
        decls: &[AssocConstDef<'tcx>],
        mut key: impl FnMut(&str) -> TokenKey,
    ) -> Option<Vec<Option<crate::semi::const_eval::ConstValue<'tcx>>>> {
        let decls = decls.iter().map(|d| (d.name, d.default.is_some()));
        in_decl_order(&self.consts, decls, &mut key)
    }

    /// The type bindings in the order of the trait's declarations `decls`,
    /// as [`ImplDef::assoc_tys`] stores them; the counterpart of
    /// [`Self::assoc_consts_in_order`].
    pub fn assoc_tys_in_order(
        &self,
        decls: &[AssocTyDef<'tcx>],
        mut key: impl FnMut(&str) -> TokenKey,
    ) -> Option<Vec<Option<Ty<'tcx>>>> {
        let decls = decls.iter().map(|d| (d.name, d.default.is_some()));
        in_decl_order(&self.types, decls, &mut key)
    }
}

/// The members an impl gives by name, in the order of the trait's
/// declarations, each a name and whether it has a default: `None` where the
/// impl omits one that has a default, and `None` overall when it omits one
/// that has none.
fn in_decl_order<V: Clone>(
    given: &[(String, V)],
    decls: impl Iterator<Item = (TokenKey, bool)>,
    key: &mut impl FnMut(&str) -> TokenKey,
) -> Option<Vec<Option<V>>> {
    let keys: Vec<TokenKey> = given.iter().map(|(name, _)| key(name)).collect();
    decls
        .map(
            |(name, has_default)| match keys.iter().position(|&k| k == name) {
                Some(at) => Some(Some(given[at].1.clone())),
                None => has_default.then_some(None),
            },
        )
        .collect()
}

/// Render the user-declared traits and impls of `db` print-ready, those of the
/// loaded packages first. Sealed traits (the builtins) and their impls are
/// skipped: they are re-registered from the compiler itself in every session,
/// never shipped.
pub fn trait_texts<'tcx>(
    db: &TraitDb<'_, 'tcx>,
    defs: &DefTable<'_>,
    resolver: &dyn Resolver<TokenKey>,
) -> (Vec<TraitText<'tcx>>, Vec<ImplText<'tcx>>) {
    render_traits(db, defs, resolver, db.all_traits(), db.all_impls())
}

/// [`trait_texts`] of the traits and impls of this package that the two
/// predicates select.
pub fn selected_trait_texts<'tcx>(
    db: &TraitDb<'_, 'tcx>,
    defs: &DefTable<'_>,
    resolver: &dyn Resolver<TokenKey>,
    select_trait: impl Fn(&TraitDef<'tcx>) -> bool,
    select_impl: impl Fn(&ImplDef<'tcx>) -> bool,
) -> (Vec<TraitText<'tcx>>, Vec<ImplText<'tcx>>) {
    let traits = db.traits().filter(|&t| select_trait(t));
    let impls = db.impls().filter(|&i| select_impl(i));
    render_traits(db, defs, resolver, traits, impls)
}

fn render_traits<'d, 'tcx: 'd>(
    db: &TraitDb<'_, 'tcx>,
    defs: &DefTable<'_>,
    resolver: &dyn Resolver<TokenKey>,
    trait_defs: impl Iterator<Item = &'d TraitDef<'tcx>>,
    impl_defs: impl Iterator<Item = &'d ImplDef<'tcx>>,
) -> (Vec<TraitText<'tcx>>, Vec<ImplText<'tcx>>) {
    let path_of = |def: DefId| {
        defs.path(def)
            .0
            .iter()
            .map(|k| resolver.resolve(*k))
            .collect::<Vec<_>>()
            .join("::")
    };
    let mut traits = Vec::new();
    for t in trait_defs {
        // Compiler-provided declarations (the construction-time builtins,
        // the site-less comparison fallback, and the scalar impls below)
        // never serialize: every session re-registers its own. A *declared*
        // sealed trait — `core`'s numeric tower — ships, `#[sealed]` and
        // all.
        if t.compiler_provided() {
            continue;
        }
        let mut generics = vec![(t.self_param, Some("Self".to_string()))];
        generics.extend(
            t.params
                .iter()
                .map(|&(name, g)| (g, Some(resolver.resolve(name).to_string()))),
        );
        traits.push(TraitText {
            def: t.def,
            is_pub: t.visibility == crate::surface::Visibility::Public,
            sealed: t.sealed,
            path: path_of(t.def),
            generics,
            supers: t
                .supertraits
                .iter()
                .map(|s| (path_of(db.trait_def(s.trait_id).def), s.args.clone()))
                .collect(),
            types: t
                .assoc_tys
                .iter()
                .map(|a| TraitTypeText {
                    name: resolver.resolve(a.name).to_string(),
                    default: a.default,
                    span: a.span,
                })
                .collect(),
            consts: t
                .assoc_consts
                .iter()
                .map(|c| TraitConstText {
                    name: resolver.resolve(c.name).to_string(),
                    ty: c.ty,
                    default: c.default.clone(),
                    span: c.span,
                })
                .collect(),
            methods: t
                .methods
                .iter()
                .map(|m| TraitMethodText {
                    regional: m.is_regional,
                    kernel: m.is_kernel,
                    name: resolver.resolve(m.name).to_string(),
                    generics: m
                        .generics
                        .iter()
                        .map(|&(name, g)| (g, Some(resolver.resolve(name).to_string())))
                        .collect(),
                    receiver: m.receiver,
                    params: m.params.clone(),
                    ret: m.ret,
                    span: m.span,
                })
                .collect(),
            file: t.file,
            span: t.span,
        });
    }
    let mut impls = Vec::new();
    for imp in impl_defs {
        // Compiler-provided impls (the no-`core` fallback's) never
        // serialize; source-declared builtin impls — including those of the
        // sealed numeric tower — ship like any other.
        if imp.compiler_provided() {
            continue;
        }
        impls.push(ImplText {
            trait_def: db.trait_def(imp.trait_ref.trait_id).def,
            generics: imp.generics.iter().map(|&g| (g, None)).collect(),
            trait_path: path_of(db.trait_def(imp.trait_ref.trait_id).def),
            args: imp.trait_ref.args.clone(),
            types: db
                .trait_def(imp.trait_ref.trait_id)
                .assoc_tys
                .iter()
                .zip(&imp.assoc_tys)
                .filter_map(|(a, ty)| Some((resolver.resolve(a.name).to_string(), (*ty)?)))
                .collect(),
            consts: db
                .trait_def(imp.trait_ref.trait_id)
                .assoc_consts
                .iter()
                .zip(&imp.assoc_consts)
                .filter_map(|(c, value)| {
                    Some((resolver.resolve(c.name).to_string(), value.clone()?))
                })
                .collect(),
            methods: imp.methods.iter().map(|&d| path_of(d)).collect(),
            file: imp.file,
            span: imp.span,
        });
    }
    (traits, impls)
}

/// A type-checked function, the unit of Semi output.
#[derive(Clone, Debug, IrFoldable, IrVisitable)]
pub struct Function<'tcx> {
    pub def: DefId,
    #[visit(skip)]
    pub name: TokenKey,
    /// Source visibility; carried so the Full phase can give exported (`pub`)
    /// instances external linkage and keep internal ones private.
    #[visit(skip)]
    pub visibility: crate::surface::Visibility,
    pub generics: Vec<(TokenKey, GenericId)>,
    /// Generics used at a `[flex]` position; their instantiations must be
    /// regional records (checked at monomorphization). See
    /// [`crate::semi::ctxt::FuncProto::regional_generics`].
    pub regional_generics: Vec<GenericId>,
    pub params: Vec<(TokenKey, VarId, Ty<'tcx>)>,
    pub return_ty: Ty<'tcx>,
    #[visit(skip)]
    pub is_regional: bool,
    #[visit(skip)]
    pub is_kernel: bool,
    /// The mode of the `#[inline]` attribute, if the function has it.
    #[visit(skip)]
    pub inline: Option<InlineMode>,
    /// The function has the `#[cold]` attribute.
    #[visit(skip)]
    pub cold: bool,
    pub body: Option<Expr<'tcx>>,
    #[visit(skip)]
    pub span: Option<Span>,
    /// The file the function is declared in; its spans (and its body's) index
    /// that file in the compilation's source cache.
    #[visit(skip)]
    pub file: FileId,
}
