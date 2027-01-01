//! The owned, context-free AST the textual-IR grammar produces.
//!
//! The lalrpop grammar builds this, and a separate re-intern pass
//! ([`crate::full::mir::build`]) rebuilds the arena-allocated MIR from it.
//! Decoupling keeps the grammar actions trivial and the interning logic in
//! ordinary, testable Rust. Names, types and string tokens are in the
//! [`Tables`] of the program, and the nodes refer to them by position.
//!
//! Every node is `{ kind, ty }`: the grammar reads an explicit `: ty` for every
//! value node, so the re-intern pass takes each type straight from the text and
//! never invents one. The two structural exceptions — `let` (always `unit`) and
//! a `Seq` (its last item's type) — are filled by the grammar actions and are
//! correct by construction. This makes the round trip value-sound, not merely
//! text-faithful.

use serde::{Deserialize, Serialize};

use crate::ir_binary::{self, table::ProgramTables};
use crate::ir_table::{NameId, PathId, Tables, TokenId, TyId};

/// A byte-offset span, file-local (the file is carried at the item level).
pub type Span = (u32, u32);

/// One source-file table entry: the dense id spans index by, and the file's
/// display name (a `<bracketed>` name denotes a virtual file whose content
/// cannot be re-read from disk).
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct FileEntry {
    pub id: u32,
    pub name: String,
}

/// A whole program: the tables, the source-file table, record instances (with
/// their ground layout), functions, exported trampolines.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct Program {
    pub tables: Tables<Ty>,
    pub drop_order: Option<crate::drop_order::DropOrder>,
    pub files: Vec<FileEntry>,
    pub trampolines: Vec<Tramp>,
    pub transforms: Vec<Transform>,
    pub records: Vec<RecordDecl>,
    pub funcs: Vec<Func>,
    pub ffi_imports: Vec<FfiImport>,
    pub ffi_textures: Vec<FfiTexture>,
    pub ffi_rc_glue: Vec<FfiRcGlue>,
    pub ffi_trait_glue: Vec<FfiTraitGlue>,
}

/// One top-level item, as the grammar yields them before partitioning.
#[derive(Clone, Debug)]
pub enum Item {
    File(FileEntry),
    /// A string literal, which is in the tables.
    String,
    Record(RecordDecl),
    Func(Func),
    Tramp(Tramp),
    Transform(Transform),
    FfiImport(FfiImport),
    FfiTexture(FfiTexture),
    FfiRcGlue(FfiRcGlue),
    FfiTraitGlue(FfiTraitGlue),
}

/// A ground record declaration: its v0 symbol, the capability it declares by
/// default, the nominal record type (path + ground args), and its field layout.
/// The layout is what makes the textual MIR self-contained — a parsed program
/// carries enough to lower records without re-consulting the elaborator.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct RecordDecl {
    pub symbol: NameId,
    pub default_cap: DefCap,
    pub ty: TyId,
    pub body: RecordBody,
    /// `#[repr(fixed)]`: uniform max-arm box sizing for a variant. Only ever
    /// set for enums (`struct` is always `false`).
    pub repr_fixed: bool,
    pub placement: Option<String>,
    pub launch: Option<crate::launch::LaunchConfig>,
}

/// A record's ground shape.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub enum RecordBody {
    /// A struct: ordered fields.
    Compound(crate::surface::CtorForm, Vec<Member>),
    /// An enum: one compound sub-record per variant, in declaration order.
    Variant(Vec<Variant>),
    /// An opaque `#[ffi]` instance: its Rust identity string and drop hook.
    Opaque {
        rust_name: String,
        drop_hook: NameId,
    },
}

/// One compound field: its ground type, whether it is a mutable `[field]` link
/// (only regional records carry these), and its source name (`None` for a tuple
/// field).
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct Member {
    pub name: Option<NameId>,
    pub is_field: bool,
    pub ty: TyId,
}

/// One enum variant: its mangled payload symbol, source name, and ordered field
/// types.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct Variant {
    pub symbol: NameId,
    pub name: NameId,
    pub form: crate::surface::CtorForm<Vec<NameId>>,
    pub fields: Vec<TyId>,
}

/// The capability a record declares by default (mirrors
/// [`crate::semi::ctxt::DefaultCap`]).
#[derive(Clone, Copy, Debug, Serialize, Deserialize)]
pub enum DefCap {
    Value,
    Shared,
    Regional,
}

impl Program {
    /// Write the body of a binary file: the [`ProgramTables`], and then all other
    /// parts as one `postcard` value.
    pub fn write(&self) -> Vec<u8> {
        let mut out = Vec::new();
        ProgramTables::write(&mut out, &self.tables);
        out.extend(ir_binary::to_bytes(self));
        out
    }

    pub fn read(mut body: &[u8]) -> Result<Self, ir_binary::Error> {
        let tables = ProgramTables::read(&mut body)?;
        let program: Self = ir_binary::from_bytes(body)?;
        Ok(Self {
            tables: tables.decode(program.tables.strings)?,
            ..program
        })
    }

    /// Partition a flat item list into a [`Program`].
    pub fn from_items(
        drop_order: Option<crate::drop_order::DropOrder>,
        items: Vec<Item>,
        tables: Tables<Ty>,
    ) -> Program {
        let mut p = Program {
            tables,
            drop_order,
            files: Vec::new(),
            records: Vec::new(),
            funcs: Vec::new(),
            trampolines: Vec::new(),
            transforms: Vec::new(),
            ffi_imports: Vec::new(),
            ffi_textures: Vec::new(),
            ffi_rc_glue: Vec::new(),
            ffi_trait_glue: Vec::new(),
        };
        for item in items {
            match item {
                Item::File(f) => p.files.push(f),
                Item::String => {}
                Item::Record(r) => p.records.push(r),
                Item::Func(f) => p.funcs.push(f),
                Item::Tramp(t) => p.trampolines.push(t),
                Item::Transform(t) => p.transforms.push(t),
                Item::FfiImport(f) => p.ffi_imports.push(f),
                Item::FfiTexture(t) => p.ffi_textures.push(t),
                Item::FfiRcGlue(g) => p.ffi_rc_glue.push(g),
                Item::FfiTraitGlue(g) => p.ffi_trait_glue.push(g),
            }
        }
        p
    }
}

#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct Func {
    /// The span of the declaration (`[start..end]` after `in <id>`).
    #[serde(with = "ir_binary::span")]
    pub span: Option<Span>,
    /// The file-table id the function's spans index (`in <id>`); absent in a
    /// hand-written dump (defaults to the table's first entry / ROOT).
    pub file: Option<u32>,
    pub transform_anchor: bool,
    pub inline: Option<crate::semi::hir::InlineMode>,
    pub cold: bool,
    pub is_pub: bool,
    pub mono_exported: bool,
    pub regional: bool,
    pub kernel: bool,
    pub symbol: NameId,
    pub params: Vec<Param>,
    pub ret: TyId,
    pub body: Option<Expr>,
}

#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct Param {
    pub var: u32,
    pub name: NameId,
    pub ty: TyId,
}

#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct Tramp {
    #[serde(with = "ir_binary::span")]
    pub span: Option<Span>,
    pub file: Option<u32>,
    pub abi: NameId,
    pub export: NameId,
    pub target: NameId,
    pub import: bool,
}

/// An `#[ffi(import)]` instance: `ffi import @sym = @boundary "texture";`.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct FfiImport {
    pub release_bindings: Vec<NameId>,
    pub symbol: NameId,
    pub boundary: NameId,
    pub texture: String,
}

/// A standalone foreign texture: `ffi texture @anchor "texture";`.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct FfiTexture {
    pub release_bindings: Vec<NameId>,
    pub anchor: NameId,
    pub texture: String,
}

/// Reussir-side rc glue: `ffi glue @acquire @release : ty;`.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct FfiRcGlue {
    pub acquire: NameId,
    pub release: NameId,
    pub ty: TyId,
}

/// Borrowed comparison glue:
/// `ffi trait glue @entry = @target : ty => ret;`.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct FfiTraitGlue {
    pub entry: NameId,
    pub target: NameId,
    pub ty: TyId,
    pub ret: TyId,
}

#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct Transform {
    #[serde(with = "ir_binary::span")]
    pub span: Option<Span>,
    pub file: Option<u32>,
    pub body: String,
}

/// A type. It refers to the types in it by their positions in the table.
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
    /// `[cap] path<args>` — a regional/value record type.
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
}

/// The per-use capability prefix printed before a record type (absent = value).
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub enum Cap {
    None,
    Flex,
    Rigid,
    Regional,
}

pub use crate::literal::{FloatLit, Integer};

/// Structural indices in the textual IR (`proj` paths, variant tags, string
/// words, field numbers) are machine-emitted and always small; the lexer hands
/// them over as [`Integer`]s, converted coarsely here (a failure means a
/// printer bug or corrupt input, like the rest of the raw layer).
pub fn small_u32(n: &Integer) -> u32 {
    u32::try_from(n).expect("index in machine-emitted IR")
}

pub fn small_u64(n: &Integer) -> u64 {
    u64::try_from(n).expect("word in machine-emitted IR")
}

pub fn small_usize(n: &Integer) -> usize {
    usize::try_from(n).expect("index in machine-emitted IR")
}

/// A character atom's code point (`char#<n>`): the `u32` must be a valid
/// Unicode scalar value (no surrogates, ≤ U+10FFFF).
pub fn char_scalar(n: &Integer) -> u32 {
    let code = small_u32(n);
    char::from_u32(code).expect("Unicode scalar value in machine-emitted IR");
    code
}

/// Parse a float token's text into its exact value.
pub fn float_lit(text: &str) -> FloatLit {
    crate::literal::parse_float(text)
}

/// A float-shaped token inside a scrutinee path: `scrut.0.1` lexes `0.1` as
/// one token, which is really two adjacent path indices — split it back.
pub fn float_path_segs(text: &str) -> Vec<u32> {
    text.split('.')
        .map(|seg| seg.parse().expect("path segment in machine-emitted IR"))
        .collect()
}

/// A typed expression node: every node carries its [`Ty`], so the re-intern pass
/// never invents a type — the printed `kind : ty` annotation is read back
/// verbatim, making the text round trip a soundness proof. The two exceptions
/// (`Let`/`Assign` are `unit`, `Seq` is its last item's type) are filled by the
/// grammar actions, not printed, and are correct by construction.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct Expr {
    /// The node's source span (`@start..end`), byte offsets into the owning
    /// item's file.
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

/// A constant value, as its literal; a sequence names its element type,
/// and a record value its record's qualified path (as in HIR, since a
/// constant record is not generic).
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

/// The variants that HIR also has come first, in the order of HIR.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub enum Kind {
    Tuple(Vec<Expr>),
    ConstInt(#[serde(with = "ir_binary::integer")] Integer),
    ConstFloat(FloatLit),
    ConstBool(bool),
    /// A Unicode scalar value, stored as its 32-bit code point.
    ConstChar(u32),
    /// An interned string literal.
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
        value: Expr,
    },
    Launch {
        symbol: NameId,
        args: Vec<Expr>,
    },
    Call {
        regional: bool,
        symbol: NameId,
        args: Vec<Expr>,
    },
    Ctor {
        symbol: NameId,
        args: Vec<Expr>,
    },
    Variant {
        symbol: NameId,
        variant: usize,
        args: Vec<Expr>,
    },
}

#[derive(Clone, Copy, Debug, Serialize, Deserialize)]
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

#[derive(Clone, Copy, Debug, Serialize, Deserialize)]
pub enum CmpOp {
    Lt,
    Gt,
    Le,
    Ge,
    Eq,
    Ne,
}

/// A scrutinee path (`scrut.0.1`) — the field indices after `scrut`.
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

/// A switch-arm label, as the grammar reads it before partitioning into a typed
/// [`Cases`]. The printer emits homogeneous labels per switch (all `#i`, all int,
/// …), with a `_` wildcard standing for the default arm.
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

/// Reassemble a `switch`'s arms into the typed [`Cases`], keyed off the first
/// non-wildcard label. (`unwrap`s assume printer-shaped input, as the textual IR
/// is machine-emitted.)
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
        // Int, or a lone wildcard.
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
