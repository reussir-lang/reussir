//! The collected trait and impl declarations.
//!
//! These are the program's trait items after name resolution. Method bodies are
//! deliberately absent in Phase 0 — only the shapes the resolver needs.

use crate::ir::{IrFoldable, IrVisitable};
use reussir_syntax::kind::TokenKey;
use reussir_syntax::source::FileId;

use crate::semi::const_eval::ConstValue;
use crate::semi::ty::{DefId, GenericId, Ty};
use crate::surface::{self, Span};

use super::{ImplId, Obligation, TraitId, TraitRef};

/// How a trait method takes its receiver. Tracked out of band because the
/// flex coloring is dropped on the generic `Self`, and `Arc<Self>` peels.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ReceiverForm {
    /// `self: Self`.
    Value,
    /// `self: Arc<Self>`.
    Arc,
    /// `self: [flex] Self` (implies `regional fn`).
    Flex,
}

/// A method declared by a trait. Bodies live on the impl side (Phase 1+).
/// Parameters are positional (`params[0]` is the receiver when one exists):
/// conformance is positional and no bodies exist, so names would serialize
/// dead weight.
#[derive(Clone, Debug, IrFoldable, IrVisitable)]
pub struct MethodSig<'tcx> {
    #[visit(skip)]
    pub name: TokenKey,
    /// The method's own generics, following the trait's in the binder.
    pub generics: Vec<(TokenKey, GenericId)>,
    /// `None` is an associated function: no receiver, every parameter
    /// ordinary, called as `Trait::f(…)` / `Type::f(…)` rather than by dot
    /// dispatch.
    #[visit(skip)]
    pub receiver: Option<ReceiverForm>,
    pub params: Vec<Ty<'tcx>>,
    pub ret: Ty<'tcx>,
    #[visit(skip)]
    pub is_regional: bool,
    #[visit(skip)]
    pub is_kernel: bool,
    #[visit(skip)]
    pub span: Option<Span>,
}

impl<'tcx> MethodSig<'tcx> {
    /// The non-receiver parameters: everything after the receiver slot, or
    /// all of them for an associated function.
    pub fn value_params(&self) -> &[Ty<'tcx>] {
        &self.params[self.receiver.is_some() as usize..]
    }
}

/// An associated type declared by a trait (`type Name;`, or `type Name =
/// Default;`). An impl binds it ([`ImplDef::assoc_tys`]) or, when the trait
/// gives a default, may omit it.
#[derive(Clone, Debug, IrFoldable, IrVisitable)]
pub struct AssocTyDef<'tcx> {
    #[visit(skip)]
    pub name: TokenKey,
    /// The type an impl that omits the binding takes, over the trait's
    /// `Self` and type parameters.
    pub default: Option<Ty<'tcx>>,
    #[visit(skip)]
    pub span: Option<Span>,
}

/// An associated const declared by a trait (`const NAME: Ty;`, or `const
/// NAME: Ty = default;`). An impl supplies its value
/// ([`ImplDef::assoc_consts`]) or, when the trait gives a default value,
/// may omit it.
#[derive(Clone, Debug, IrFoldable, IrVisitable)]
pub struct AssocConstDef<'tcx> {
    #[visit(skip)]
    pub name: TokenKey,
    /// A constant type ([`Elaborator::check_const_ty`]).
    ///
    /// [`Elaborator::check_const_ty`]: crate::semi::ctxt::Elaborator::check_const_ty
    pub ty: Ty<'tcx>,
    /// The value an impl that omits the const takes.
    pub default: Option<ConstValue<'tcx>>,
    #[visit(skip)]
    pub span: Option<Span>,
}

/// A trait declaration.
#[derive(Clone, Debug, IrFoldable, IrVisitable)]
pub struct TraitDef<'tcx> {
    pub id: TraitId,
    /// The trait's path-keyed identity in the [`DefTable`] — the single
    /// source of its name and module for display, resolution, and
    /// serialization.
    ///
    /// [`DefTable`]: crate::semi::resolve::DefTable
    pub def: DefId,
    #[visit(skip)]
    pub visibility: surface::Visibility,
    /// A sealed trait cannot be implemented by user code: the builtin
    /// value-class traits (whose operations lower by ground type) and the
    /// structural `Sync`.
    #[visit(skip)]
    pub sealed: bool,
    /// The implicit `Self` parameter. `GenericId(0)`-unallocated for the
    /// builtins (their defs predate the elaborator's generics table);
    /// `fresh_generic`-allocated for user traits.
    pub self_param: GenericId,
    /// The trait's declared (non-`Self`) type parameters.
    pub params: Vec<(TokenKey, GenericId)>,
    /// Super-traits (`trait Sub: Super`). These subsume the old hard-coded class
    /// DAG: `Integral: Num` is just a super-trait edge.
    pub supertraits: Vec<TraitRef<'tcx>>,
    pub methods: Vec<MethodSig<'tcx>>,
    pub assoc_tys: Vec<AssocTyDef<'tcx>>,
    pub assoc_consts: Vec<AssocConstDef<'tcx>>,
    #[visit(skip)]
    pub span: Option<Span>,
    #[visit(skip)]
    pub file: FileId,
}

/// An impl declaration.
#[derive(Clone, Debug, IrFoldable, IrVisitable)]
pub struct ImplDef<'tcx> {
    #[visit(skip)]
    pub id: ImplId,
    /// The impl's own generics (`impl<…>`).
    pub generics: Vec<GenericId>,
    /// The trait being implemented; `trait_ref.args[0]` is `self_ty`.
    pub trait_ref: TraitRef<'tcx>,
    pub self_ty: Ty<'tcx>,
    /// Obligations the impl assumes (`where …`; populated from the block
    /// generics' inline bounds this cut).
    pub where_clauses: Vec<Obligation<'tcx>>,
    /// The declared method bodies, as function defs in *trait-method order*
    /// — the future `TraitCall { method index }` targets. Empty for the
    /// builtin (method-less) impls.
    pub methods: Vec<DefId>,
    /// The associated const values the impl defines, in *trait-const
    /// order*; `None` where the impl omits a const and the trait's default
    /// value applies.
    pub assoc_consts: Vec<Option<ConstValue<'tcx>>>,
    /// The associated types the impl binds, in *trait-type order* and over
    /// the impl's generics; `None` where the impl omits a binding and the
    /// trait's default applies.
    pub assoc_tys: Vec<Option<Ty<'tcx>>>,
    #[visit(skip)]
    pub span: Option<Span>,
    #[visit(skip)]
    pub file: FileId,
}

impl<'tcx> TraitDef<'tcx> {
    /// The trait's own parameters, `Self` first.
    pub fn own_params(&self) -> impl Iterator<Item = GenericId> + '_ {
        std::iter::once(self.self_param).chain(self.params.iter().map(|&(_, g)| g))
    }

    /// The trait's own parameters bound to the arguments of a reference to
    /// it, the implementing type first.
    pub fn binder(
        &self,
        args: impl IntoIterator<Item = Ty<'tcx>>,
    ) -> rustc_hash::FxHashMap<GenericId, Ty<'tcx>> {
        self.own_params().zip(args).collect()
    }

    /// Whether this trait is compiler-provided — a sealed builtin or the
    /// site-less comparison-tower fallback — rather than declared by
    /// source or a loaded interface. Compiler-provided declarations never
    /// serialize: every session re-registers its own.
    pub fn compiler_provided(&self) -> bool {
        self.span.is_none() && self.file == FileId::ROOT
    }

    /// Whether a method or a constant of the trait has this name.
    pub fn has_member(&self, name: TokenKey) -> bool {
        self.methods.iter().any(|method| method.name == name)
            || (self.assoc_consts.iter()).any(|constant| constant.name == name)
    }
}

impl ImplDef<'_> {
    /// Whether this impl is compiler-provided (the method-less scalar
    /// impls of the comparison tower); see [`TraitDef::compiler_provided`].
    pub fn compiler_provided(&self) -> bool {
        self.span.is_none() && self.file == FileId::ROOT
    }
}
