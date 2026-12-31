//! The owned, context-free AST the HIR grammar (`semi/hir/grammar.lalrpop`) produces.
//!
//! Mirrors [`crate::full::mir::raw`] (the MIR side) and reuses its operator/
//! capability enums, but the call forms carry a `#path` + type-argument list
//! (the HIR is pre-mono and item-keyed, not symbol-keyed) and types/functions
//! may mention generics (`$n`). A fully elaborated HIR has no inference
//! holes, so the textual form does not represent them.
//!
//! Names, paths, types and string literals are in the tables of the [`Program`]; the
//! rest of the tree refers to them by position.

pub use crate::full::mir::raw::{
    ArithOp, Cap, CmpOp, FileEntry, FloatLit, Integer, Span, char_scalar, float_lit,
    float_path_segs, small_u32, small_u64, small_usize,
};
pub use crate::ir_table::{NameId, PathId, TableBuilder, Tables, TokenId, TyId};

use serde::{Deserialize, Serialize};

use crate::feature::{Feature, FeatureSet};
use crate::ir_binary;
use crate::ir_table::position;
use crate::semi::hir::InlineMode;

/// The whole HIR program: enough to resume into monomorphization — the record
/// declarations and trampoline roots mono needs, plus the elaborated functions.
/// The serialized form does not have the items, because a file has them in tables
/// ([`super::interface`]).
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct Program {
    pub tables: Tables<Ty>,
    pub drop_order: Option<crate::drop_order::DropOrder>,
    /// The `.rri` interface header, when the dump is a package interface
    /// rather than a plain HIR program: `interface 1 package "demo"
    /// producer "rrc …";`, always the first item. A binary file has these
    /// values only in its own header.
    #[serde(skip)]
    pub header: Option<InterfaceHeader>,
    pub files: Vec<FileEntry>,
    pub trampolines: Vec<Tramp>,
    pub transforms: Vec<Transform>,
    pub ffi_preludes: Vec<FfiPrelude>,
    #[serde(skip)]
    pub records: Vec<Record>,
    #[serde(skip)]
    pub funcs: Vec<Func>,
    /// The bodies of the functions.
    #[serde(skip)]
    pub bodies: Vec<FuncBody>,
    #[serde(skip)]
    pub traits: Vec<TraitItem>,
    #[serde(skip)]
    pub impls: Vec<ImplItem>,
}

/// The position of a body in [`Program::bodies`].
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct BodyId(pub u32);

/// A trait declaration item. `generics[0]` is the implicit `Self` binder.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct TraitItem {
    #[serde(with = "ir_binary::span")]
    pub span: Option<Span>,
    pub file: Option<u32>,
    /// A `#[lang("…")]` marker naming the language item this declares.
    pub lang: Option<String>,
    /// `#[sealed]`: no user impls; the compiler provides them.
    pub sealed: bool,
    pub is_pub: bool,
    pub path: PathId,
    pub generics: Vec<Generic>,
    /// Super-trait references: qualified path + full argument list
    /// (`args[0]` = `Self`).
    pub supers: Vec<(PathId, Vec<TyId>)>,
    pub types: Vec<TraitTypeItem>,
    pub consts: Vec<TraitConstItem>,
    pub methods: Vec<TraitMethodItem>,
}

/// An associated type declaration.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct TraitTypeItem {
    #[serde(with = "ir_binary::span")]
    pub span: Option<Span>,
    pub name: NameId,
    pub default: Option<TyId>,
}

/// An associated const declaration.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct TraitConstItem {
    #[serde(with = "ir_binary::span")]
    pub span: Option<Span>,
    pub name: NameId,
    pub ty: TyId,
    pub default: Option<ConstValue>,
}

/// A constant value, as its literal; a sequence names its element type,
/// and a record value its record's qualified path.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub enum ConstValue {
    Scalar(crate::semi::const_eval::ConstScalar),
    Seq {
        elem: TyId,
        #[serde(with = "ir_binary::nested")]
        elems: Vec<ConstValue>,
    },
    Record {
        path: PathId,
        variant: Option<usize>,
        #[serde(with = "ir_binary::nested")]
        fields: Vec<ConstValue>,
    },
}

/// A trait method signature; parameters are positional types with the
/// receiver at `params[0]`.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct TraitMethodItem {
    #[serde(with = "ir_binary::span")]
    pub span: Option<Span>,
    pub regional: bool,
    pub kernel: bool,
    pub name: NameId,
    pub generics: Vec<Generic>,
    pub receiver: RecvForm,
    pub params: Vec<TyId>,
    pub ret: TyId,
}

/// The serialized receiver form tag; `Value` is the unmarked default, and
/// `None` (spelled `!`) is an associated function without a receiver.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub enum RecvForm {
    Value,
    Arc,
    Flex,
    None,
}

/// An impl item: trait path + full argument list (`args[0]` = self type),
/// the associated const values by name, and the method definitions by
/// qualified path in trait-method order.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct ImplItem {
    #[serde(with = "ir_binary::span")]
    pub span: Option<Span>,
    pub file: Option<u32>,
    pub generics: Vec<Generic>,
    pub trait_path: PathId,
    pub args: Vec<TyId>,
    pub types: Vec<(NameId, TyId)>,
    pub consts: Vec<(NameId, ConstValue)>,
    pub methods: Vec<PathId>,
}

/// The `.rri` header: format integer, the package the interface describes,
/// and the exact producing-compiler version string. Both strings gate loading
/// (see *agentic-note*: design-rri); the parser only carries them.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct InterfaceHeader {
    pub format: u32,
    pub package: String,
    pub producer: String,
}

/// One top-level item, as the grammar yields them before partitioning.
#[derive(Clone, Debug)]
pub enum Item {
    File(FileEntry),
    /// A string literal, which is in the tables.
    String,
    Record(Record),
    Tramp(Tramp),
    Transform(Transform),
    FfiPrelude(FfiPrelude),
    Func(Func, Option<FuncBody>),
    Trait(TraitItem),
    Impl(ImplItem),
}

impl Program {
    /// The number of a source file must be its position in the table, because
    /// the items use it as a position.
    pub fn check_files(&self) -> Result<(), String> {
        let wrong = self
            .files
            .iter()
            .enumerate()
            .find(|(i, file)| file.id as usize != *i);
        match wrong {
            Some((i, file)) => Err(format!(
                "source-file table is not dense: entry {i} declares id {}",
                file.id
            )),
            None => Ok(()),
        }
    }

    pub fn from_items(
        header: Option<InterfaceHeader>,
        drop_order: Option<crate::drop_order::DropOrder>,
        items: Vec<Item>,
        tables: Tables<Ty>,
    ) -> Program {
        let mut p = Program {
            tables,
            drop_order,
            header,
            files: Vec::new(),
            records: Vec::new(),
            trampolines: Vec::new(),
            transforms: Vec::new(),
            ffi_preludes: Vec::new(),
            funcs: Vec::new(),
            bodies: Vec::new(),
            traits: Vec::new(),
            impls: Vec::new(),
        };
        for item in items {
            match item {
                Item::File(f) => p.files.push(f),
                Item::String => {}
                Item::Record(r) => p.records.push(r),
                Item::Tramp(t) => p.trampolines.push(t),
                Item::Transform(t) => p.transforms.push(t),
                Item::FfiPrelude(f) => p.ffi_preludes.push(f),
                Item::Func(mut f, body) => {
                    f.body = body.map(|body| {
                        let id = BodyId(position(p.bodies.len()));
                        p.bodies.push(body);
                        id
                    });
                    p.funcs.push(f);
                }
                Item::Trait(t) => p.traits.push(t),
                Item::Impl(i) => p.impls.push(i),
            }
        }
        p
    }
}

/// A foreign source block (`extern "rust" "..." in <file>;`).
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct FfiPrelude {
    #[serde(with = "ir_binary::span")]
    pub span: Option<Span>,
    pub file: Option<u32>,
    pub abi: NameId,
    pub body: String,
}

/// A record declaration carrying what mono reads: its path/kind/default cap, its
/// generic parameters (with the `regional` ones marked), and its field layout.
/// Field types, names, and `pub` visibility markers are serialized so the
/// resumed HIR resolves ground record layouts identically and dependent
/// packages see the same field-access rights through a `.rri`.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct Record {
    #[serde(with = "ir_binary::span")]
    pub span: Option<Span>,
    /// The file-table id the record's span indexes (`in <id>`).
    pub file: Option<u32>,
    /// A `#[lang("…")]` marker naming the language item this declares.
    pub lang: Option<String>,
    pub is_pub: bool,
    pub default_cap: DefaultCap,
    /// `#[repr(fixed)]`: uniform max-arm box sizing for an enum. Only ever set
    /// for enums (`struct` is always `false`).
    pub repr_fixed: bool,
    pub placement: Option<String>,
    pub launch: Option<crate::launch::LaunchConfig>,
    pub kind: RecordKind,
    pub path: PathId,
    pub generics: Vec<Generic>,
    pub body: RecordBody,
}

/// A record's field layout in the HIR form.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub enum RecordBody {
    /// A struct's ordered fields.
    Compound(crate::surface::CtorForm, Vec<Member>),
    /// An enum's variants, in declaration order.
    Variant(Vec<Variant>),
    /// An opaque `#[ffi]` record: the Rust type path it aliases.
    Opaque(String),
}

/// One compound field: a `pub` visibility marker, an optional source name
/// (absent for a tuple field), a `[field]`-mutability marker, and its type.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct Member {
    pub is_pub: bool,
    pub name: Option<NameId>,
    pub is_field: bool,
    pub ty: TyId,
}

/// One enum variant: its source name and ordered field types.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct Variant {
    pub name: NameId,
    pub form: crate::surface::CtorForm<Vec<NameId>>,
    pub fields: Vec<TyId>,
}

#[derive(Clone, Copy, Debug, Serialize, Deserialize)]
pub enum DefaultCap {
    Value,
    Shared,
    Regional,
}

#[derive(Clone, Copy, Debug, Serialize, Deserialize)]
pub enum RecordKind {
    Struct,
    Enum,
}

/// An exported trampoline root: its C name/abi and the ground internal target.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct Tramp {
    #[serde(with = "ir_binary::span")]
    pub span: Option<Span>,
    pub file: Option<u32>,
    pub abi: NameId,
    pub name: NameId,
    pub target: PathId,
    pub ty_args: Vec<TyId>,
}

#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct Transform {
    #[serde(with = "ir_binary::span")]
    pub span: Option<Span>,
    pub file: Option<u32>,
    pub body: String,
}

#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct Func {
    #[serde(with = "ir_binary::span")]
    pub span: Option<Span>,
    /// The file-table id the function's spans index (`in <id>`).
    pub file: Option<u32>,
    /// A `#[lang("…")]` marker naming the language item this declares.
    pub lang: Option<String>,
    pub transform_anchor: bool,
    pub inline: Option<InlineMode>,
    pub cold: bool,
    /// A `#[requires("…")]` marker: the registry names of the optional
    /// features the function needs.
    pub requires: Vec<String>,
    pub is_pub: bool,
    pub regional: bool,
    pub kernel: bool,
    pub path: PathId,
    pub generics: Vec<Generic>,
    pub params: Vec<Param>,
    pub ret: TyId,
    /// A declaration has no body.
    pub body: Option<BodyId>,
}

impl Func {
    /// The features that the `#[requires]` marker names.
    pub fn requirements(&self) -> Result<FeatureSet, String> {
        let mut needed = FeatureSet::EMPTY;
        for name in &self.requires {
            let feature = Feature::from_name(name)
                .ok_or_else(|| format!("unknown feature `{name}` in `#[requires]`"))?;
            needed.insert(feature);
        }
        Ok(needed)
    }
}

/// A function's body in the HIR form.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub enum FuncBody {
    /// An elaborated expression body.
    Expr(Expr),
    /// An `#[ffi(import)]` foreign body (`= ffi "...";`).
    Ffi(String),
}

/// A generic parameter binder: its id and whether it sits at a `[flex]` position
/// (and so must be instantiated regionally).
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct Generic {
    pub regional: bool,
    /// The binder's source name (`$0 (T)`), carried so `[:T:]` placeholders
    /// in foreign bodies still resolve when an imported generic
    /// `#[ffi(import)]` instantiates in a consumer package. Absent in older
    /// dumps; the rebuild then falls back to the positional `$n` spelling.
    pub name: Option<NameId>,
    /// The trait paths of the binder's serialized bounds
    /// (`$0 (T): Num + Sync`). Empty in dumps that predate bounds.
    pub bounds: Vec<PathId>,
}

#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct Param {
    pub var: u32,
    pub name: NameId,
    pub ty: TyId,
}

/// An entry of the type table. It refers only to entries before it.
/// The variants that MIR also has come first, in the order of MIR.
#[derive(Clone, Debug, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub enum Ty {
    Tuple(Vec<TyId>),
    Signed(u16),
    Unsigned(u16),
    Ieee(u16),
    BFloat16,
    Bool,
    Str,
    Char,
    Unit,
    Bottom,
    Nullable(TyId),
    ConstSeq(TyId),
    BigInt(crate::semi::ty::BigIntTy),
    Cell {
        inner: TyId,
        kind: crate::semi::ty::CellKind,
    },
    Arc(TyId),
    Record {
        cap: Cap,
        path: PathId,
        args: Vec<TyId>,
    },
    Closure {
        params: Vec<TyId>,
        ret: TyId,
    },
    /// `[elem; extents…]` — a statically shaped array.
    Array {
        elem: TyId,
        dims: Vec<u64>,
    },
    DefaultPlacement,
    GenericAddrSpace,
    Simd {
        elem: TyId,
        dims: Vec<u64>,
        scalable: bool,
    },
    Ptr {
        space: TyId,
        kind: crate::semi::ty::PtrKind,
    },
    DevArray {
        elem: TyId,
        dims: Vec<u64>,
        placement: Option<TyId>,
    },
    Token,
    Future(Vec<TyId>),
    /// `Tensor<elem>` (rank zero) or `Tensor<[elem; extents…]>`.
    Tensor {
        elem: TyId,
        dims: Vec<u64>,
    },
    /// The position of a type parameter in the list of its item. The list of a
    /// trait method comes after the list of the trait.
    Generic(u32),
    /// An associated type: the trait's qualified path and full argument
    /// list (`args[0]` is the implementing type), then the type's name.
    Assoc {
        path: PathId,
        args: Vec<TyId>,
        name: NameId,
    },
}

/// A typed HIR node — every node carries its [`Ty`] (see the MIR twin
/// [`crate::full::mir::raw::Expr`]); the re-intern pass reads it rather than
/// inventing one. `Let` is the lone structural exception (always `unit`).
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct Expr {
    /// The node's source span (`[start..end]`), byte offsets into the owning
    /// function's file.
    #[serde(with = "ir_binary::span")]
    pub span: Option<Span>,
    pub ty: TyId,
    #[serde(with = "ir_binary::nested")]
    pub kind: Box<Kind>,
}

impl Expr {
    pub fn new(kind: Kind, ty: TyId) -> Expr {
        Expr {
            span: None,
            ty,
            kind: Box::new(kind),
        }
    }

    pub fn with_span(mut self, span: Option<Span>) -> Expr {
        self.span = span;
        self
    }
}

/// The variants that MIR also has come first, in the order of MIR.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub enum Kind {
    Tuple(Vec<Expr>),
    ConstInt(#[serde(with = "ir_binary::integer")] Integer),
    ConstFloat(FloatLit),
    ConstBool(bool),
    /// A Unicode scalar value, stored as its 32-bit code point.
    ConstChar(u32),
    /// An interned string literal, by its token.
    GlobalStr(TokenId),
    ConstSeq(Vec<ConstValue>),
    Var(u32),
    Poison,
    Negate(Expr),
    Not(Expr),
    Arith(Expr, ArithOp, Expr),
    Cmp(Expr, CmpOp, Expr),
    Cast(Expr, TyId),
    TypeOffset(TyId),
    If(Expr, Expr, Expr),
    While {
        state: u32,
        initial: Expr,
        condition: Expr,
        body: Expr,
    },
    RegionRun(Expr),
    Async {
        captures: Vec<(u32, TyId)>,
        body: Expr,
    },
    Proj(Expr, Vec<u32>),
    Assign(Expr, u32, Expr),
    Seq(Vec<Expr>),
    NullableCall(Option<Expr>),
    /// `intrinsic#<family>#<name>#<imm>(args…)` — a `core::intrinsic` call.
    Intrinsic {
        family: NameId,
        name: NameId,
        imm: u32,
        args: Vec<Expr>,
    },
    ClosureCall {
        target: Expr,
        args: Vec<Expr>,
    },
    Closure {
        captures: Vec<(u32, TyId)>,
        params: Vec<(u32, TyId)>,
        body: Expr,
    },
    /// `array#<op>(args…)` — a built-in array op; a `tabulate`/`fold`
    /// kernel closure is an ordinary argument.
    ArrayOp {
        op: NameId,
        args: Vec<Expr>,
    },
    /// `tensor#<op>(args…)` — a built-in tensor op.
    TensorOp {
        op: NameId,
        args: Vec<Expr>,
    },
    Match(Expr, Box<Tree>),
    Let {
        var: u32,
        name: NameId,
        /// The binding name's own span (distinct from the node's).
        #[serde(with = "ir_binary::span")]
        name_span: Option<Span>,
        value: Expr,
    },
    Launch {
        path: PathId,
        ty_args: Vec<TyId>,
        args: Vec<Expr>,
    },
    FuncCall {
        regional: bool,
        path: PathId,
        ty_args: Vec<TyId>,
        args: Vec<Expr>,
    },
    TraitCall {
        path: PathId,
        method: u32,
        ty_args: Vec<TyId>,
        args: Vec<Expr>,
    },
    TraitConst {
        path: PathId,
        ty_args: Vec<TyId>,
        name: NameId,
    },
    CompoundCall {
        path: PathId,
        ty_args: Vec<TyId>,
        args: Vec<Expr>,
    },
    VariantCall {
        path: PathId,
        ty_args: Vec<TyId>,
        variant: usize,
        args: Vec<Expr>,
    },
}

/// A scrutinee path (the field indices after `scrut`).
pub type Path = Vec<u32>;

/// A pattern binding: a local variable bound to a scrutinee path.
pub type Binding = (u32, Path);

#[derive(Clone, Debug, Serialize, Deserialize)]
pub enum Tree {
    Uncovered,
    Unreachable,
    Leaf {
        bindings: Vec<Binding>,
        body: Expr,
    },
    Guard {
        bindings: Vec<Binding>,
        guard: Expr,
        #[serde(with = "ir_binary::nested")]
        success: Box<Tree>,
        #[serde(with = "ir_binary::nested")]
        failure: Box<Tree>,
    },
    Switch {
        scrutinee: Path,
        #[serde(with = "ir_binary::nested")]
        cases: Cases,
    },
}

#[derive(Clone, Debug, Serialize, Deserialize)]
pub enum Cases {
    Int {
        cases: Vec<IntCase>,
        ranges: Vec<(Range, Tree)>,
        default: Box<Tree>,
    },
    Bool {
        if_true: Box<Tree>,
        if_false: Box<Tree>,
    },
    Char {
        cases: Vec<(u32, Tree)>,
        default: Box<Tree>,
    },
    Ctor(Vec<Tree>),
    Str {
        cases: Vec<(TokenId, Tree)>,
        default: Box<Tree>,
    },
    Nullable {
        non_null: Box<Tree>,
        null: Box<Tree>,
    },
}

/// An arm of an integer switch for one value.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct IntCase {
    #[serde(with = "ir_binary::integer")]
    pub value: Integer,
    pub tree: Tree,
}

/// A range arm of an integer switch: `k..` or `..k`.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub enum Range {
    AtLeast(#[serde(with = "ir_binary::integer")] Integer),
    AtMost(#[serde(with = "ir_binary::integer")] Integer),
}

/// A switch-arm label (see [`crate::full::mir::raw::Label`]).
#[derive(Clone, Debug)]
pub enum Label {
    Int(Integer),
    Range(Range),
    Ctor(usize),
    Str(TokenId),
    Bool(bool),
    Char(u32),
    NonNull,
    Null,
    Wildcard,
}

/// Reassemble a `switch`'s arms into the typed [`Cases`] (see the MIR twin,
/// [`crate::full::mir::raw::build_switch`]).
pub fn build_switch(scrutinee: Path, arms: Vec<(Label, Tree)>) -> Tree {
    let kind = arms
        .iter()
        .map(|(l, _)| l)
        .find(|l| !matches!(l, Label::Wildcard));
    let cases = match kind {
        Some(Label::Bool(_)) => {
            let (mut if_true, mut if_false) = (None, None);
            for (l, t) in arms {
                match l {
                    Label::Bool(true) => if_true = Some(Box::new(t)),
                    Label::Bool(false) => if_false = Some(Box::new(t)),
                    _ => {}
                }
            }
            Cases::Bool {
                if_true: if_true.unwrap(),
                if_false: if_false.unwrap(),
            }
        }
        Some(Label::Char(_)) => {
            let (mut cases, mut default) = (Vec::new(), None);
            for (l, t) in arms {
                match l {
                    Label::Char(c) => cases.push((c, t)),
                    Label::Wildcard => default = Some(Box::new(t)),
                    _ => {}
                }
            }
            Cases::Char {
                cases,
                default: default.unwrap(),
            }
        }
        Some(Label::Ctor(_)) => {
            let mut v: Vec<(usize, Tree)> = arms
                .into_iter()
                .filter_map(|(l, t)| match l {
                    Label::Ctor(i) => Some((i, t)),
                    _ => None,
                })
                .collect();
            v.sort_by_key(|(i, _)| *i);
            Cases::Ctor(v.into_iter().map(|(_, t)| t).collect())
        }
        Some(Label::NonNull | Label::Null) => {
            let (mut non_null, mut null) = (None, None);
            for (l, t) in arms {
                match l {
                    Label::NonNull => non_null = Some(Box::new(t)),
                    Label::Null => null = Some(Box::new(t)),
                    _ => {}
                }
            }
            Cases::Nullable {
                non_null: non_null.unwrap(),
                null: null.unwrap(),
            }
        }
        Some(Label::Str(_)) => {
            let (mut cases, mut default) = (Vec::new(), None);
            for (l, t) in arms {
                match l {
                    Label::Str(s) => cases.push((s, t)),
                    Label::Wildcard => default = Some(Box::new(t)),
                    _ => {}
                }
            }
            Cases::Str {
                cases,
                default: default.unwrap(),
            }
        }
        _ => {
            let (mut cases, mut ranges, mut default) = (Vec::new(), Vec::new(), None);
            for (l, t) in arms {
                match l {
                    Label::Int(value) => cases.push(IntCase { value, tree: t }),
                    Label::Range(r) => ranges.push((r, t)),
                    Label::Wildcard => default = Some(Box::new(t)),
                    _ => {}
                }
            }
            Cases::Int {
                cases,
                ranges,
                default: default.unwrap(),
            }
        }
    };
    Tree::Switch { scrutinee, cases }
}

/// The spelling of a scalar-type token appearing as a *path segment*: a
/// builtin-impl member declares under the scalar head's spelling
/// (`std::hash::Hash::u64::hash`), which lexes as a type token rather than
/// an ident. Widths the printer never emits degrade to an unresolvable
/// name instead of failing the parse.
pub(crate) fn signed_segment(w: u16) -> &'static str {
    match w {
        8 => "i8",
        16 => "i16",
        32 => "i32",
        64 => "i64",
        128 => "i128",
        _ => "i0",
    }
}

/// See [`signed_segment`].
pub(crate) fn unsigned_segment(w: u16) -> &'static str {
    match w {
        8 => "u8",
        16 => "u16",
        32 => "u32",
        64 => "u64",
        128 => "u128",
        _ => "u0",
    }
}

/// See [`signed_segment`].
pub(crate) fn fp_segment(w: u16) -> &'static str {
    match w {
        16 => "f16",
        32 => "f32",
        64 => "f64",
        _ => "f0",
    }
}
