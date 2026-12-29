//! Language items: the declarations the compiler itself must know.
//!
//! A lang item ties a name the compiler wires into checking (a numeric
//! tower trait, an operator trait, the `Ordering` enum) to an actual
//! declaration. The declaration comes from one of two places, in
//! precedence order:
//!
//! 1. **Source or a loaded interface** carrying `#[lang("…")]` — how the
//!    `core` package hands the compiler its declarations, complete with
//!    real source locations for diagnostics, debug info, and the LSP.
//! 2. **The compiler's fallback table** (`builtin_traits!`) — what a
//!    session gets when no `core` is compiled against: unit tests, bare
//!    `rrc file.rr`, the REPL today. Fallback items carry no source
//!    location until their declarations migrate into `core`.
//!
//! The wired numeric/marker tower is fallback-registered in every session
//! for now; migrated items will suppress their fallback entry instead
//! (a later PR in this series).

use rustc_hash::FxHashMap;

use crate::feature::Feature;
use crate::semi::traits::TraitId;
use crate::semi::traits::builtins::Builtins;
use crate::semi::ty::DefId;

/// A `core::intrinsic` operation, as a lang item: the marker on the
/// prototype `core` declares for it, so the operation has a real
/// declaration site (locations for diagnostics, debug info, the LSP)
/// while checking and lowering stay wired in the compiler.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub enum IntrinsicItem {
    Object(crate::intrinsic::ObjectFn),
    Panic,
    PjrtLaunch,
    Math(crate::intrinsic::MathFn),
    Array(crate::intrinsic::ArrayFn),
    Tensor(crate::intrinsic::TensorFn),
    Cell(crate::intrinsic::CellFn),
    Str(crate::intrinsic::StrFn),
    ConstSeq(crate::intrinsic::ConstSeqFn),
    Pjrt(crate::intrinsic::PjrtFn),
    BigInt(crate::intrinsic::BigIntFn),
    Ptr(crate::intrinsic::PtrFn),
    Simd(crate::intrinsic::SimdFn),
}

impl IntrinsicItem {
    pub fn family(self) -> &'static str {
        match self {
            IntrinsicItem::Object(_) => "object",
            IntrinsicItem::Panic => "panic",
            IntrinsicItem::PjrtLaunch => "pjrt",
            IntrinsicItem::Math(_) => "math",
            IntrinsicItem::Array(_) => "array",
            IntrinsicItem::Tensor(_) => "tensor",
            IntrinsicItem::Cell(_) => "cell",
            IntrinsicItem::Str(_) => "str",
            IntrinsicItem::ConstSeq(_) => "const_seq",
            IntrinsicItem::Pjrt(_) => "pjrt",
            IntrinsicItem::BigInt(_) => "bigint",
            IntrinsicItem::Ptr(_) => "ptr",
            IntrinsicItem::Simd(_) => "simd",
        }
    }

    pub fn op_name(self) -> &'static str {
        match self {
            IntrinsicItem::Object(f) => f.as_str(),
            IntrinsicItem::Panic => "panic",
            IntrinsicItem::PjrtLaunch => "launch",
            IntrinsicItem::Math(f) => f.as_str(),
            IntrinsicItem::Array(f) => f.as_str(),
            IntrinsicItem::Tensor(f) => f.as_str(),
            IntrinsicItem::Cell(f) => f.as_str(),
            IntrinsicItem::Str(f) => f.as_str(),
            IntrinsicItem::ConstSeq(f) => f.as_str(),
            IntrinsicItem::Pjrt(f) => f.as_str(),
            IntrinsicItem::BigInt(f) => f.as_str(),
            IntrinsicItem::Ptr(f) => f.as_str(),
            IntrinsicItem::Simd(f) => f.as_str(),
        }
    }

    /// The optional feature a program needs to call this intrinsic.
    pub fn required_feature(self) -> Option<Feature> {
        match self {
            IntrinsicItem::PjrtLaunch | IntrinsicItem::Tensor(_) => Some(Feature::OpenXla),
            IntrinsicItem::BigInt(_) => Some(Feature::Rcgmp),
            _ => None,
        }
    }

    /// Whether `path` is a module of `core` that the compiler knows without a
    /// declaration.
    pub(crate) fn is_module(path: &[&str]) -> bool {
        match path {
            ["core"] | ["core", "intrinsic" | "object" | "ptr" | "simd"] => true,
            // These two modules have types, but no functions.
            ["core", "intrinsic", "arc" | "nullable"] => true,
            ["core", "intrinsic", family] => Self::parser(family).is_some(),
            _ => false,
        }
    }

    pub(crate) fn from_parts(family: &str, name: &str) -> Option<IntrinsicItem> {
        Self::parser(family)?(name)
    }

    /// The function that finds an intrinsic of `family` by its name.
    fn parser(family: &str) -> Option<fn(&str) -> Option<IntrinsicItem>> {
        use crate::intrinsic::{
            ArrayFn, BigIntFn, CellFn, ConstSeqFn, MathFn, ObjectFn, PjrtFn, StrFn, TensorFn,
        };
        let parser: fn(&str) -> Option<IntrinsicItem> = match family {
            "object" => |name| ObjectFn::parse(name).map(IntrinsicItem::Object),
            "panic" => |name| (name == "panic").then_some(IntrinsicItem::Panic),
            "pjrt" => |name| match name {
                "launch" => Some(IntrinsicItem::PjrtLaunch),
                _ => PjrtFn::parse(name).map(IntrinsicItem::Pjrt),
            },
            "math" => |name| MathFn::parse(name).map(IntrinsicItem::Math),
            "array" => |name| ArrayFn::parse(name).map(IntrinsicItem::Array),
            "tensor" => |name| TensorFn::parse(name).map(IntrinsicItem::Tensor),
            "cell" => |name| CellFn::parse(name).map(IntrinsicItem::Cell),
            "str" => |name| StrFn::parse(name).map(IntrinsicItem::Str),
            "const_seq" => |name| ConstSeqFn::parse(name).map(IntrinsicItem::ConstSeq),
            "bigint" => |name| BigIntFn::parse(name).map(IntrinsicItem::BigInt),
            _ => return None,
        };
        Some(parser)
    }
}

/// A built-in type *former* — `Arc`, `Nullable`, `ConstSeq`, `Tensor`, the pointers, and the cell family —
/// as a lang item: the marker on the anchor record `core` declares for
/// it. The former itself stays wired (its canonical
/// `core::intrinsic::…` spelling and bare prelude name resolve in
/// `ty_eval` by spelling, never through the anchor); the anchor supplies
/// the declaration site for diagnostics, debug info, and the LSP.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub enum FormerItem {
    Tensor,
    TensorFuture,
    TensorToken,
    Arc,
    Nullable,
    ConstSeq,
    DevArray,
    DefaultPlacement,
    /// One per [`crate::semi::ty::PtrKind`].
    Ptr,
    ConstPtr,
    GenericAddrSpace,
    /// One per [`crate::semi::ty::CellKind`].
    Cell,
    RefCell,
    Atomic,
    Mutex,
    FlatLock,
    RwLock,
}

impl FormerItem {
    pub const ALL: [FormerItem; 17] = [
        FormerItem::Tensor,
        FormerItem::TensorFuture,
        FormerItem::TensorToken,
        FormerItem::Arc,
        FormerItem::Nullable,
        FormerItem::ConstSeq,
        FormerItem::DevArray,
        FormerItem::DefaultPlacement,
        FormerItem::Ptr,
        FormerItem::ConstPtr,
        FormerItem::GenericAddrSpace,
        FormerItem::Cell,
        FormerItem::RefCell,
        FormerItem::Atomic,
        FormerItem::Mutex,
        FormerItem::FlatLock,
        FormerItem::RwLock,
    ];

    /// Declaration-anchor arity. Future declares its minimum payload; the
    /// intrinsic source former accepts one or more payload arguments.
    pub fn arity(self) -> usize {
        match self {
            FormerItem::DevArray => 2,
            FormerItem::DefaultPlacement
            | FormerItem::TensorToken
            | FormerItem::GenericAddrSpace => 0,
            _ => 1,
        }
    }

    /// The optional feature a program needs to name this former.
    pub fn required_feature(self) -> Option<Feature> {
        match self {
            FormerItem::TensorFuture | FormerItem::TensorToken => Some(Feature::OpenXla),
            _ => None,
        }
    }

    pub fn name(self) -> &'static str {
        match self {
            FormerItem::Tensor => "tensor",
            FormerItem::TensorFuture => "tensor_future",
            FormerItem::TensorToken => "tensor_token",
            FormerItem::Arc => "arc",
            FormerItem::Nullable => "nullable",
            FormerItem::ConstSeq => "const_seq",
            FormerItem::DevArray => "dev_array",
            FormerItem::DefaultPlacement => "default_placement",
            FormerItem::Ptr => "ptr",
            FormerItem::ConstPtr => "const_ptr",
            FormerItem::GenericAddrSpace => "generic_addr_space",
            FormerItem::Cell => "cell",
            FormerItem::RefCell => "ref_cell",
            FormerItem::Atomic => "atomic",
            FormerItem::Mutex => "mutex",
            FormerItem::FlatLock => "flat_lock",
            FormerItem::RwLock => "rw_lock",
        }
    }
}

/// A method of an operator trait, which one operator is sugar for: `a + b`
/// is `Add::add(a, b)` and `a >> n` is `Shift::shr(a, n)`.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub enum OperatorMethod {
    Add,
    Sub,
    Mul,
    Div,
    Rem,
    Neg,
    BitAnd,
    BitOr,
    BitXor,
    Not,
    Shl,
    Shr,
}

impl OperatorMethod {
    pub const ALL: [OperatorMethod; 12] = [
        OperatorMethod::Add,
        OperatorMethod::Sub,
        OperatorMethod::Mul,
        OperatorMethod::Div,
        OperatorMethod::Rem,
        OperatorMethod::Neg,
        OperatorMethod::BitAnd,
        OperatorMethod::BitOr,
        OperatorMethod::BitXor,
        OperatorMethod::Not,
        OperatorMethod::Shl,
        OperatorMethod::Shr,
    ];

    /// The trait that declares the method.
    pub fn trait_(self) -> OperatorTrait {
        match self {
            OperatorMethod::Add => OperatorTrait::Add,
            OperatorMethod::Sub => OperatorTrait::Sub,
            OperatorMethod::Mul => OperatorTrait::Mul,
            OperatorMethod::Div => OperatorTrait::Div,
            OperatorMethod::Rem => OperatorTrait::Rem,
            OperatorMethod::Neg => OperatorTrait::Neg,
            OperatorMethod::BitAnd => OperatorTrait::BitAnd,
            OperatorMethod::BitOr => OperatorTrait::BitOr,
            OperatorMethod::BitXor => OperatorTrait::BitXor,
            OperatorMethod::Not => OperatorTrait::Not,
            OperatorMethod::Shl | OperatorMethod::Shr => OperatorTrait::Shift,
        }
    }

    /// The method's name in its trait.
    pub fn name(self) -> &'static str {
        match self {
            OperatorMethod::Add => "add",
            OperatorMethod::Sub => "sub",
            OperatorMethod::Mul => "mul",
            OperatorMethod::Div => "div",
            OperatorMethod::Rem => "rem",
            OperatorMethod::Neg => "neg",
            OperatorMethod::BitAnd => "bitand",
            OperatorMethod::BitOr => "bitor",
            OperatorMethod::BitXor => "bitxor",
            OperatorMethod::Not => "not",
            OperatorMethod::Shl => "shl",
            OperatorMethod::Shr => "shr",
        }
    }

    /// The built-in operation of a binary operator's method; the unary
    /// `Neg` and `Not` have none.
    pub fn arith(self) -> Option<crate::semi::hir::ArithOp> {
        use crate::semi::hir::ArithOp;
        Some(match self {
            OperatorMethod::Add => ArithOp::Add,
            OperatorMethod::Sub => ArithOp::Sub,
            OperatorMethod::Mul => ArithOp::Mul,
            OperatorMethod::Div => ArithOp::Div,
            OperatorMethod::Rem => ArithOp::Mod,
            OperatorMethod::BitAnd => ArithOp::BitAnd,
            OperatorMethod::BitOr => ArithOp::BitOr,
            OperatorMethod::BitXor => ArithOp::BitXor,
            OperatorMethod::Shl => ArithOp::Shl,
            OperatorMethod::Shr => ArithOp::Shr,
            OperatorMethod::Neg | OperatorMethod::Not => return None,
        })
    }
}

/// The trait of one operator: `a + b` is a call of `Add::add`. Declared by
/// `core::ops`, sealed, and wired like the numeric tower.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub enum OperatorTrait {
    Add,
    Sub,
    Mul,
    Div,
    Rem,
    Neg,
    BitAnd,
    BitOr,
    BitXor,
    Not,
    /// `a << n` and `a >> n`, one method each.
    Shift,
}

impl OperatorTrait {
    /// In `Builtins` field order.
    pub const ALL: [OperatorTrait; 11] = [
        OperatorTrait::Add,
        OperatorTrait::Sub,
        OperatorTrait::Mul,
        OperatorTrait::Div,
        OperatorTrait::Rem,
        OperatorTrait::Neg,
        OperatorTrait::BitAnd,
        OperatorTrait::BitOr,
        OperatorTrait::BitXor,
        OperatorTrait::Not,
        OperatorTrait::Shift,
    ];

    pub fn name(self) -> &'static str {
        match self {
            OperatorTrait::Add => "add",
            OperatorTrait::Sub => "sub",
            OperatorTrait::Mul => "mul",
            OperatorTrait::Div => "div",
            OperatorTrait::Rem => "rem",
            OperatorTrait::Neg => "neg",
            OperatorTrait::BitAnd => "bit_and",
            OperatorTrait::BitOr => "bit_or",
            OperatorTrait::BitXor => "bit_xor",
            OperatorTrait::Not => "not",
            OperatorTrait::Shift => "shift",
        }
    }

    /// The method of this trait named `name`.
    pub fn method(self, name: &str) -> Option<OperatorMethod> {
        OperatorMethod::ALL
            .into_iter()
            .find(|m| m.trait_() == self && m.name() == name)
    }

    /// The operator traits of the compiler's own table, in [`Self::ALL`]
    /// order.
    fn builtin_ids(table: &Builtins) -> [TraitId; 11] {
        [
            table.add,
            table.sub,
            table.mul,
            table.div,
            table.rem,
            table.neg,
            table.bit_and,
            table.bit_or,
            table.bit_xor,
            table.not,
            table.shift,
        ]
    }

    /// The operator whose trait in the compiler's own table is `id`, which
    /// is the trait in use where no source declares the lang item.
    pub fn of_builtin(id: TraitId) -> Option<OperatorTrait> {
        Self::ALL
            .into_iter()
            .zip(Self::builtin_ids(&Builtins::IDS))
            .find_map(|(op, builtin)| (builtin == id).then_some(op))
    }

    /// Whether the operator computes on numbers: every one but `!`.
    pub fn is_numeric(self) -> bool {
        self != OperatorTrait::Not
    }
}

/// Every language item the compiler recognizes. Closed: an unknown
/// `#[lang("…")]` name is a diagnostic, so the set is versioned with the
/// compiler.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub enum LangItem {
    /// The numeric/marker tower — wired, fallback-registered today.
    Num,
    Integral,
    FloatingPoint,
    PtrLike,
    Sync,
    AddrSpace,
    /// An operator's class of operands — wired, fallback-registered.
    Operator(OperatorTrait),
    /// The comparison tower — declared by `core` (a later PR in this
    /// series); the slots exist so its source can land without a compiler
    /// release in between.
    PartialEq,
    Eq,
    PartialOrd,
    Ord,
    /// `core::cmp::Ordering`, the result of `Ord::cmp`.
    Ordering,
    /// `core::ptr::PtrArithFlag`, the constant flag of a pointer offset
    /// ([`crate::intrinsic::PtrArithFlag`]).
    PtrArithFlag,
    /// `core::num::Nat` and `core::num::Int`: enums whose constructors and
    /// patterns are those of the built-in arbitrary-precision integers
    /// ([`crate::semi::ty::BigIntTy`]). Naming either enum names the built-in
    /// type, never a record.
    Nat,
    Int,
    /// A `core::intrinsic` operation's prototype
    /// (`#[lang("core::intrinsic::math::sqrt")]`).
    Intrinsic(IntrinsicItem),
    /// A built-in type former's anchor record (`#[lang("arc")]`).
    Former(FormerItem),
}

/// What kind of declaration a lang item must be.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum LangItemKind {
    Trait,
    Record,
    Function,
}

impl LangItem {
    /// The wired numeric/marker tower, in `Builtins` field order — the
    /// items whose [`LangItems`] fields repoint when a declaration binds.
    pub const TOWER: [LangItem; 6] = [
        LangItem::Num,
        LangItem::Integral,
        LangItem::FloatingPoint,
        LangItem::PtrLike,
        LangItem::Sync,
        LangItem::AddrSpace,
    ];

    /// The fixed (non-intrinsic) items, for enumeration.
    pub const FIXED: [LangItem; 14] = [
        LangItem::Num,
        LangItem::Integral,
        LangItem::FloatingPoint,
        LangItem::PtrLike,
        LangItem::Sync,
        LangItem::AddrSpace,
        LangItem::PartialEq,
        LangItem::Eq,
        LangItem::PartialOrd,
        LangItem::Ord,
        LangItem::Ordering,
        LangItem::PtrArithFlag,
        LangItem::Nat,
        LangItem::Int,
    ];

    /// The attribute spelling: `#[lang("partial_eq")]`,
    /// `#[lang("core::intrinsic::math::sqrt")]`.
    pub fn name(self) -> String {
        match self {
            LangItem::Num => "num".into(),
            LangItem::Integral => "integral".into(),
            LangItem::FloatingPoint => "floating_point".into(),
            LangItem::PtrLike => "ptr_like".into(),
            LangItem::Sync => "sync".into(),
            LangItem::AddrSpace => "addr_space".into(),
            LangItem::Operator(op) => op.name().into(),
            LangItem::PartialEq => "partial_eq".into(),
            LangItem::Eq => "eq".into(),
            LangItem::PartialOrd => "partial_ord".into(),
            LangItem::Ord => "ord".into(),
            LangItem::Ordering => "ordering".into(),
            LangItem::PtrArithFlag => "ptr_arith_flag".into(),
            LangItem::Nat => "nat".into(),
            LangItem::Int => "int".into(),
            LangItem::Intrinsic(IntrinsicItem::Object(op)) => {
                format!("core::object::{}", op.as_str())
            }
            LangItem::Intrinsic(IntrinsicItem::Ptr(op)) => format!("core::ptr::{}", op.as_str()),
            LangItem::Intrinsic(IntrinsicItem::Simd(op)) => {
                format!("core::simd::{}", op.as_str())
            }
            LangItem::Intrinsic(op) => {
                format!("core::intrinsic::{}::{}", op.family(), op.op_name())
            }
            LangItem::Former(f) => f.name().into(),
        }
    }

    pub fn from_name(name: &str) -> Option<LangItem> {
        if let Some(op) = name.strip_prefix("core::object::") {
            return crate::intrinsic::ObjectFn::parse(op)
                .map(IntrinsicItem::Object)
                .map(LangItem::Intrinsic);
        }
        if let Some(op) = name.strip_prefix("core::ptr::") {
            return crate::intrinsic::PtrFn::parse(op)
                .map(IntrinsicItem::Ptr)
                .map(LangItem::Intrinsic);
        }
        if let Some(op) = name.strip_prefix("core::simd::") {
            return crate::intrinsic::SimdFn::parse(op)
                .map(IntrinsicItem::Simd)
                .map(LangItem::Intrinsic);
        }
        if let Some(rest) = name.strip_prefix("core::intrinsic::") {
            let (family, op) = rest.split_once("::")?;
            return IntrinsicItem::from_parts(family, op).map(LangItem::Intrinsic);
        }
        if let Some(former) = FormerItem::ALL.into_iter().find(|f| f.name() == name) {
            return Some(LangItem::Former(former));
        }
        if let Some(op) = OperatorTrait::ALL.into_iter().find(|op| op.name() == name) {
            return Some(LangItem::Operator(op));
        }
        Self::FIXED.into_iter().find(|item| item.name() == name)
    }

    /// Whether the item is a trait the checker reaches through a
    /// [`LangItems`] field, which a declaration repoints.
    pub fn is_wired(self) -> bool {
        matches!(self, LangItem::Operator(_)) || Self::TOWER.contains(&self)
    }

    /// The comparison tower's traits, in declaration (and fallback
    /// registration) order. `Ordering` is a record, not part of this set.
    pub const CMP_TRAITS: [LangItem; 4] = [
        LangItem::PartialEq,
        LangItem::Eq,
        LangItem::PartialOrd,
        LangItem::Ord,
    ];

    pub fn is_cmp_trait(self) -> bool {
        Self::CMP_TRAITS.contains(&self)
    }

    pub fn kind(self) -> LangItemKind {
        match self {
            LangItem::Ordering
            | LangItem::PtrArithFlag
            | LangItem::Nat
            | LangItem::Int
            | LangItem::Former(_) => LangItemKind::Record,
            LangItem::Intrinsic(_) => LangItemKind::Function,
            _ => LangItemKind::Trait,
        }
    }
}

/// The session's lang-item registry: the wired tower ids plus every
/// `#[lang]`-declared item. Lives on the elaborator; declarations are
/// insertion-ordered so the REPL checkpoint is a plain length and a
/// rejected batch retracts exactly its own (the same truncate-and-retain
/// scheme every other elaborator table uses).
pub struct LangItems {
    pub num: TraitId,
    pub integral: TraitId,
    pub floating_point: TraitId,
    pub ptr_like: TraitId,
    /// Marker (auto) trait: a value may be reached from any thread,
    /// concurrently; answered structurally, never by impl search.
    pub sync: TraitId,
    /// The address spaces of opaque pointers; its impls decide which types
    /// may be the `A` of `Ptr<A>`.
    pub addr_space: TraitId,
    /// The operator classes, in [`OperatorTrait::ALL`] order.
    operators: [TraitId; 11],
    /// The construction-time builtin ids, in [`LangItem::TOWER`] order
    /// followed by [`OperatorTrait::ALL`] order — retained after the wired
    /// fields repoint, so bare-name resolution can recognize (and
    /// substitute) a builtin hit.
    builtin: [TraitId; 17],
    declared: Vec<(LangItem, DefId)>,
}

/// The wired trait ids: [`LangItem::TOWER`] order, then
/// [`OperatorTrait::ALL`] order.
pub(crate) type WiredTraits = [TraitId; 17];

impl LangItems {
    /// A registry over the fallback-registered tower.
    pub fn new(fallback: Builtins) -> Self {
        let mut lang = LangItems {
            num: fallback.num,
            integral: fallback.integral,
            floating_point: fallback.floating_point,
            ptr_like: fallback.ptr_like,
            sync: fallback.sync,
            addr_space: fallback.addr_space,
            operators: OperatorTrait::builtin_ids(&fallback),
            builtin: [fallback.num; 17],
            declared: Vec::new(),
        };
        lang.builtin = lang.fields();
        lang
    }

    /// The class of operands of `op`.
    pub fn operator(&self, op: OperatorTrait) -> TraitId {
        self.operators[op as usize]
    }

    /// The operator whose class `id` is.
    pub fn operator_of(&self, id: TraitId) -> Option<OperatorTrait> {
        OperatorTrait::ALL
            .into_iter()
            .find(|&op| self.operator(op) == id)
    }

    /// Point a wired tower field at `id` — the declared trait (`core`'s)
    /// takes over from the construction builtin, so everything the checker
    /// wires through the field (literal bounds, arithmetic obligations,
    /// defaulting, the structural `Sync` answer, the `Num ⊴ PartialOrd`
    /// edge) follows the declaration.
    pub(crate) fn repoint(&mut self, item: LangItem, id: TraitId) {
        match item {
            LangItem::Num => self.num = id,
            LangItem::Integral => self.integral = id,
            LangItem::FloatingPoint => self.floating_point = id,
            LangItem::PtrLike => self.ptr_like = id,
            LangItem::Sync => self.sync = id,
            LangItem::AddrSpace => self.addr_space = id,
            LangItem::Operator(op) => self.operators[op as usize] = id,
            _ => {}
        }
    }

    /// The wired fields — the REPL checkpoint's snapshot (a rejected batch
    /// that repointed them must restore the builtins).
    pub(crate) fn fields(&self) -> WiredTraits {
        let mut fields = [self.num; 17];
        fields[..6].copy_from_slice(&[
            self.num,
            self.integral,
            self.floating_point,
            self.ptr_like,
            self.sync,
            self.addr_space,
        ]);
        fields[6..].copy_from_slice(&self.operators);
        fields
    }

    pub(crate) fn restore_fields(&mut self, fields: WiredTraits) {
        [
            self.num,
            self.integral,
            self.floating_point,
            self.ptr_like,
            self.sync,
            self.addr_space,
        ] = fields[..6].try_into().expect("six tower traits");
        self.operators = fields[6..].try_into().expect("ten operator traits");
    }

    /// Whether `id` is a construction builtin whose lang item a declaration
    /// has taken over: the declared trait stands for it everywhere.
    pub fn is_superseded(&self, id: TraitId) -> bool {
        self.builtin
            .iter()
            .zip(self.fields())
            .any(|(&builtin, active)| builtin == id && active != id)
    }

    /// Substitute a bare-name hit on a *construction builtin* with the
    /// declared tower item, when one is bound: `T: Num` keeps resolving at
    /// the crate root in plain sessions, and resolves to `core`'s
    /// declaration the moment an interface (or the batch itself) binds it.
    /// Module-local shadows are their own defs and pass through untouched.
    pub fn override_builtin(&self, def: DefId, db: &crate::semi::traits::TraitDb<'_>) -> DefId {
        LangItem::TOWER
            .into_iter()
            .chain(OperatorTrait::ALL.map(LangItem::Operator))
            .zip(self.builtin)
            .find(|&(_, builtin_id)| db.trait_def(builtin_id).def == def)
            .and_then(|(item, _)| self.get(item))
            .unwrap_or(def)
    }

    /// Bind `item` to `def`. `Err` returns the prior declaration for the
    /// duplicate diagnostic (re-declaring the *same* def is idempotent —
    /// the same interface loaded twice).
    pub fn declare(&mut self, item: LangItem, def: DefId) -> Result<(), DefId> {
        match self.get(item) {
            None => {
                self.declared.push((item, def));
                Ok(())
            }
            Some(prior) if prior == def => Ok(()),
            Some(prior) => Err(prior),
        }
    }

    /// The declared def of `item`, if any source/interface declared it.
    pub fn get(&self, item: LangItem) -> Option<DefId> {
        self.declared
            .iter()
            .find(|&&(i, _)| i == item)
            .map(|&(_, def)| def)
    }

    /// Every `#[lang]`-declared binding, def-keyed — the serialization
    /// view (`.rri` emission re-prints the markers; the wired fallback
    /// tower is compiler-provided and never serializes).
    pub fn declared_by_def(&self) -> FxHashMap<DefId, LangItem> {
        self.declared
            .iter()
            .map(|&(item, def)| (def, item))
            .collect()
    }

    /// Whether `def` is a built-in type former's anchor record — a
    /// declaration site, not a nominal type (the former resolves by
    /// spelling; the anchor cannot be constructed).
    pub fn is_former_anchor(&self, def: DefId) -> bool {
        matches!(self.item_of(def), Some(LangItem::Former(_)))
    }

    /// The built-in integer whose constructors the enum `def` declares.
    pub fn bigint_of(&self, def: DefId) -> Option<crate::semi::ty::BigIntTy> {
        use crate::semi::ty::BigIntTy;
        match self.item_of(def)? {
            LangItem::Nat => Some(BigIntTy::Nat),
            LangItem::Int => Some(BigIntTy::Int),
            _ => None,
        }
    }

    /// The enum declaring the constructors of the built-in integer `ty`.
    pub fn bigint_def(&self, ty: crate::semi::ty::BigIntTy) -> Option<DefId> {
        use crate::semi::ty::BigIntTy;
        self.get(match ty {
            BigIntTy::Nat => LangItem::Nat,
            BigIntTy::Int => LangItem::Int,
        })
    }

    /// The lang item bound to `def`, if any.
    pub fn item_of(&self, def: DefId) -> Option<LangItem> {
        self.declared
            .iter()
            .find(|&&(_, d)| d == def)
            .map(|&(item, _)| item)
    }

    /// Whether `def` is a bound intrinsic prototype — a location anchor,
    /// not a callable value (calls to its path are intercepted as the
    /// intrinsic itself).
    pub fn is_intrinsic_def(&self, def: DefId) -> bool {
        self.declared
            .iter()
            .any(|&(item, d)| d == def && matches!(item, LangItem::Intrinsic(_)))
    }

    /// The checkpoint counter, in the elaborator's truncate-and-retain
    /// scheme.
    pub(crate) fn len(&self) -> usize {
        self.declared.len()
    }

    pub(crate) fn truncate(&mut self, len: usize) {
        self.declared.truncate(len);
    }
}

#[cfg(test)]
mod async_former_tests {
    use super::{FormerItem, LangItem};

    #[test]
    fn tensor_async_formers_have_family_scoped_names() {
        assert_eq!(FormerItem::TensorFuture.name(), "tensor_future");
        assert_eq!(FormerItem::TensorToken.name(), "tensor_token");
        assert_eq!(FormerItem::TensorFuture.arity(), 1);
        assert_eq!(FormerItem::TensorToken.arity(), 0);
        assert_eq!(
            LangItem::from_name("tensor_future"),
            Some(LangItem::Former(FormerItem::TensorFuture))
        );
        assert_eq!(
            LangItem::from_name("tensor_token"),
            Some(LangItem::Former(FormerItem::TensorToken))
        );
        assert_eq!(LangItem::from_name("future"), None);
        assert_eq!(LangItem::from_name("token"), None);
    }
}
