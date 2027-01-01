//! Evaluating surface types into interned [`Ty`]s, including the capability
//! ("flexivity") coloring of regional records.
//!
//! A `[regional]` record is a type that can be *created locally* inside a region.
//! Flexivity is the per-use color such a value carries; the four [`Flexivity`]
//! states mean:
//!
//! * **Flex** — a live, freshly created regional object. Its `[field]` links can
//!   be mutated while inside the region, and it can be passed to a `regional`
//!   function, but it *cannot be materialized*: it cannot escape the region —
//!   neither returned/frozen-out without first freezing, nor **captured by a
//!   closure** (a capture would let it outlive the region).
//! * **Rigid** — the frozen form: immutable, and *materializable* (it may escape
//!   the region). Freezing on region exit turns Flex into Rigid.
//! * **Regional** — not a value's birth state, but the "inherit my container's
//!   flexivity" color of a `[field]` mutable link: read through a Flex container
//!   it is mutable, through a Rigid one it is frozen. Because nested links
//!   *inherit* rather than store their own flexivity, freezing only the *head*
//!   re-interprets them all at once — so [`Elaborator::freeze_region`] is O(1),
//!   with no recursion.
//! * **Irrelevant** — a non-regional (value/shared) record; primitives carry no
//!   flexivity.
//!
//! Lifecycle: create ⟶ Flex ──(freeze on escape)──▶ Rigid (materializable).
//!
//! Representation note: a regional record's *type annotation* is evaluated by
//! `eval_type` to an unpinned [`Flexivity::Regional`], which
//! [`Elaborator::eval_type_flex`] then pins to Flex (`[flex]`) or Rigid. A
//! freshly *constructed* regional record is different: it is born Flex directly
//! (the checker's `record_ty`) — the live, region-local form, so it is
//! immediately assignable and freezes to Rigid on region exit
//! ([`Elaborator::freeze_region`] maps Flex/Regional → Rigid). Because `unify`
//! ignores flexivity, that Flex value still flows into a binding/return annotated
//! otherwise (e.g. `[rigid]`), where the annotation's coloring is what is read. A
//! `[field]` mutable link is wrapped in `Nullable` (nullable, and
//! reassignable in-region), so *assembling* (assigning) and *projecting*
//! (reading) those fields ride the `Nullable` machinery — and so
//! [`Elaborator::refine_flex`] looks through a `Nullable` head when pinning a
//! binding. Generics are left uncolored — their modality is resolved at
//! monomorphization.

use reussir_syntax::kind::TokenKey;

use crate::semi::const_eval::{ConstScalar, ConstValue};
use crate::semi::infer::{Instantiation, shape::Dim};
use crate::semi::lang::FormerItem;
use crate::semi::resolve::DefKind;
use crate::semi::traits::sync::{SyncEnv, SyncVerdict, lifts_below_arc, wf_arc};
use crate::semi::ty::{DefId, Flexivity, FpTy, GenericId, IntTy, Ty, TyKind};
use crate::surface::{self, FpType, IntegralType, TypeKind};

use super::ctxt::{DefaultCap, Elaborator, RecordFields};

impl<'a, 'tcx> Elaborator<'a, 'tcx> {
    /// Evaluate an exported or reusable declaration type. Each `_` is a local
    /// inference variable and cannot be retained across function contexts.
    pub fn eval_decl_type(&mut self, ty: &surface::Type) -> Ty<'tcx> {
        let mut holes = Vec::new();
        inferred_spans(ty, &mut holes);
        if holes.is_empty() {
            self.eval_type(ty)
        } else {
            for span in holes {
                self.error(Some(span), "`_` is not allowed in a declaration; write the type, the extent, or `?` for a runtime extent");
            }
            // Do not allocate local inference IDs in a declaration, even during
            // error recovery: entering the next function resets their context.
            self.tcx.mk_unit()
        }
    }

    /// Declaration counterpart of [`Self::eval_type_flex`].
    pub fn eval_decl_type_flex(&mut self, ty: &surface::Type, is_flex: bool) -> Ty<'tcx> {
        let t = self.eval_decl_type(ty);
        self.refine_flex(t, is_flex)
    }

    /// Evaluate a surface type, coloring concrete regional records as
    /// `Regional` (later refined by [`Elaborator::eval_type_flex`]).
    pub fn eval_type(&mut self, ty: &surface::Type) -> Ty<'tcx> {
        let evaluated = self.eval_type_unchecked(ty);
        if let Some(reason) = crate::semi::ty::scalable_storage_rejection(evaluated) {
            self.error(Some(ty.span()), reason);
            return self.tcx.mk(TyKind::Bottom);
        }
        evaluated
    }

    fn eval_type_unchecked(&mut self, ty: &surface::Type) -> Ty<'tcx> {
        let kind = ty.kind();
        match &kind {
            TypeKind::TypeIntegral(it) => self.tcx.mk_int(match it {
                IntegralType::Signed(w) => IntTy::Signed(*w),
                IntegralType::Unsigned(w) => IntTy::Unsigned(*w),
            }),
            TypeKind::TypeFp(fp) => self.tcx.mk_fp(match fp {
                FpType::Ieee(w) => FpTy::Ieee(*w),
                FpType::BFloat16 => FpTy::BFloat16,
            }),
            TypeKind::TypeBool => self.tcx.mk_bool(),
            TypeKind::TypeStr => self.tcx.mk_str(),
            TypeKind::TypeChar => self.tcx.mk_char(),
            TypeKind::TypeUnit => self.tcx.mk_unit(),
            TypeKind::TypeTuple(fields) => {
                let fields: Vec<_> = fields
                    .iter()
                    .map(|t| self.eval_type_flex(t, false))
                    .collect();
                self.tcx.mk_tuple(&fields)
            }
            TypeKind::TypeArrow(args, ret) => {
                let args: Vec<Ty> = args.iter().map(|a| self.eval_type(a)).collect();
                let ret = self.eval_type(ret);
                self.tcx.mk_closure(&args, ret)
            }
            TypeKind::TypeExpr(path, args) => self.eval_type_expr(path, args, ty.span()),
            TypeKind::TypeArray(elem, extents) => self.eval_array_type(elem, extents, ty.span()),
            TypeKind::TypeArrayAny(_) => {
                self.error(Some(ty.span()), ANY_EXTENTS_OUTSIDE_BUILTIN_IMPL);
                self.tcx.mk(TyKind::Bottom)
            }
            TypeKind::TypeInfer => self.infer.new_hole_ty(),
        }
    }

    fn eval_type_expr(
        &mut self,
        path: &surface::Path,
        args: &[surface::Type],
        span: surface::Span,
    ) -> Ty<'tcx> {
        let key = path.basename;

        // A bare generic parameter in scope.
        if path.segments.is_empty()
            && let Some(&generic) = self.generic_names.get(&key)
        {
            if !args.is_empty() {
                self.error(
                    Some(span),
                    format!("generic `{}` cannot take type arguments", self.sym(key)),
                );
            }
            return self.tcx.mk_generic(generic);
        }

        // An associated type, named through a type parameter (`T::Name`)
        // or, in a trait or one of its impls, through `Self`.
        if let [qualifier] = path.segments.as_slice() {
            let named = match self.generic_names.get(qualifier) {
                Some(&generic) => Some(self.generic_assoc_ty(generic, key, span)),
                None if self.self_alias.is_some() && self.sym(*qualifier) == "Self" => {
                    Some(self.self_assoc_ty(key, span))
                }
                None => None,
            };
            if let Some(ty) = named {
                if !args.is_empty() {
                    self.error(Some(span), "an associated type takes no type arguments");
                }
                return ty;
            }
        }

        // `Self` inside an impl member: the applied target type. Contextual —
        // with no alias in scope, `Self` stays an ordinary identifier (the
        // language has no reserved words).
        if path.segments.is_empty()
            && let Some(alias) = self.self_alias
            && self.sym(key) == "Self"
        {
            if !args.is_empty() {
                self.error(Some(span), "`Self` takes no type arguments");
            }
            return alias;
        }

        // Expand `import` bindings before the builtin-name checks so an
        // imported builtin type former spells the same as the original.
        // Generics were checked first — a binding never shadows one.
        let expanded = self.expand_path(path);
        let path = expanded.as_ref().unwrap_or(path);
        let key = path.basename;

        // The prelude builtin type formers live in `core::intrinsic::cell`
        // (the cell kinds — the synchronization kinds are just special
        // cells) and `core::intrinsic::nullable` (`Nullable`); their bare
        // names are default-imported as a prelude, so a bare spelling
        // resolves here unless a user record of the same name shadows it —
        // the same precedence a real import would have. The canonical
        // qualified spelling always names the builtin (`core` is reserved).
        let bare_unshadowed = path.segments.is_empty() && self.defs.resolve_record(key).is_none();

        // The cell type constructors: `Cell<T>` is the plain get/set cell;
        // `RefCell<T>` the exclusive flavor with guarded read-modify-write;
        // `Atomic<T>`, `Mutex<T>`, `FlatLock<T>`, and `RwLock<T>` are the
        // synchronization kinds (thread-safety design §4), each with its own
        // element bound checked by [`Elaborator::report_cell_wf`].
        if (bare_unshadowed || self.is_core_intrinsic_prefix(&path.segments, "cell"))
            && let Some(kind) = crate::semi::ty::CellKind::parse(self.sym(key))
        {
            let name = kind.surface_name();
            return match args {
                [inner] => {
                    let inner = self.eval_type(inner);
                    if self.records_complete {
                        // Same staging as `Arc` wf: the lock kinds' `Sync`
                        // element bound needs record members, so annotation
                        // sites evaluated before fields populate are
                        // re-checked by the post-populate sweep.
                        self.report_cell_wf(inner, kind, Some(span));
                    }
                    self.tcx.mk_cell(inner, kind)
                }
                _ => {
                    self.error(
                        Some(span),
                        format!("`{name}` takes exactly one type argument"),
                    );
                    self.tcx.mk(TyKind::Bottom)
                }
            };
        }

        // The built-in nullable type, `core::intrinsic::nullable::Nullable`.
        if (bare_unshadowed || self.is_core_intrinsic_prefix(&path.segments, "nullable"))
            && self.sym(key) == "Nullable"
        {
            return match args {
                [inner] => {
                    let inner = self.eval_type(inner);
                    // A nullable only accepts a non-null pointer-like inner
                    // (rc/record/closure/…): it encodes the null case in the
                    // pointer's own representation, so a scalar or a nested
                    // nullable has no place to store the discriminant. Reject a
                    // *concretely* non-pointer inner now; generics/holes are left
                    // for the later groundness check, and records are the
                    // intended case.
                    if is_concretely_non_pointer(inner) {
                        self.error(
                            Some(span),
                            format!(
                                "`Nullable` inner type `{}` is not a pointer-like type",
                                self.ty_display(inner)
                            ),
                        );
                    }
                    self.tcx.mk_nullable(inner)
                }
                _ => {
                    self.error(Some(span), "`Nullable` takes exactly one type argument");
                    self.tcx.mk(TyKind::Bottom)
                }
            };
        }

        // The built-in atomic-rc coloring, `core::intrinsic::arc::Arc`.
        // `Arc<X>` is the shared rc box `X` — a `[shared]` record, an array,
        // or a closure — whose refcount is adjusted atomically, so the value
        // may cross threads; everything but the rc discipline is `X`'s own.
        if (bare_unshadowed || self.is_core_intrinsic_prefix(&path.segments, "arc"))
            && self.sym(key) == "Arc"
        {
            return match args {
                [inner] => {
                    let inner = self.eval_type(inner);
                    // Only a shared rc box can be arc-colored: the box layout
                    // is the inner type's own, with atomic counting. A
                    // generic/hole/bottom inner is deferred to the
                    // instantiation check (it lands with `Arc` construction;
                    // until then a generic inner can only be grounded from an
                    // already-checked `Arc` annotation).
                    if let Some(kind) = self.arc_inner_rejection(inner) {
                        self.error(
                            Some(span),
                            format!(
                                "`Arc` inner type `{}` is not a `[shared]` record, array, closure, or built-in integer ({kind})",
                                self.ty_display(inner)
                            ),
                        );
                    } else if self.records_complete {
                        // Body-position annotations run after record fields
                        // populate, so the member (`Sync`) half of the wf
                        // check answers here. Signature and member positions
                        // evaluate earlier and blocked — the post-populate
                        // sweep re-checks them.
                        self.report_arc_wf(inner, Some(span));
                    }
                    self.tcx.mk_arc(inner)
                }
                _ => {
                    self.error(Some(span), "`Arc` takes exactly one type argument");
                    self.tcx.mk(TyKind::Bottom)
                }
            };
        }

        // The built-in constant sequence, `core::intrinsic::const_seq::ConstSeq`.
        if (bare_unshadowed || self.is_core_intrinsic_prefix(&path.segments, "const_seq"))
            && self.sym(key) == "ConstSeq"
        {
            return match args {
                [elem] => {
                    let elem = self.eval_type(elem);
                    // A record element's fields decide: checked once they
                    // populate (`report_const_seq_wf`), as for cells.
                    if self.records_complete {
                        self.report_const_seq_wf(elem, Some(span));
                    }
                    self.tcx.mk_const_seq(elem)
                }
                _ => {
                    self.error(Some(span), "`ConstSeq` takes exactly one type argument");
                    self.tcx.mk(TyKind::Bottom)
                }
            };
        }

        if (bare_unshadowed || self.is_core_intrinsic_prefix(&path.segments, "tensor"))
            && self.sym(key) == "Token"
        {
            self.require_former(FormerItem::TensorToken, "`Token`", Some(span));
            if !args.is_empty() {
                self.error(Some(span), "`Token` takes no type arguments");
            }
            return self.tcx.mk(TyKind::Token);
        }
        if (bare_unshadowed || self.is_core_intrinsic_prefix(&path.segments, "tensor"))
            && self.sym(key) == "Future"
        {
            self.require_former(FormerItem::TensorFuture, "`Future`", Some(span));
            if args.is_empty() {
                self.error(
                    Some(span),
                    "`Future` takes one or more tensor type arguments",
                );
            }
            let payloads: Vec<_> = args.iter().map(|arg| self.eval_type(arg)).collect();
            for &payload in &payloads {
                if future_payload_rejection(payload).is_some() {
                    self.error(Some(span), "`Future` payload must be a Tensor type");
                }
            }
            return self.tcx.mk_future(&payloads);
        }

        // Tensor's shape syntax resembles an array but does not construct a
        // host array: shapes larger than the host allocation limit are valid. A scalar argument denotes a rank-zero tensor.
        if (bare_unshadowed || self.is_core_intrinsic_prefix(&path.segments, "tensor"))
            && self.sym(key) == "Tensor"
        {
            return match args {
                [inner] => {
                    // `None`: the rank is not known, as in `Tensor<_>`.
                    let (elem, dims) = match inner.kind() {
                        TypeKind::TypeInfer => (self.eval_type(inner), None),
                        TypeKind::TypeArray(elem, extents) => {
                            let elem = self.eval_type(&elem);
                            let dims = extents
                                .iter()
                                .map(|extent| match extent {
                                    surface::ArrayExtent::Dynamic(_) => {
                                        Dim::Known(crate::semi::ty::DYNAMIC_EXTENT)
                                    }
                                    surface::ArrayExtent::Infer(_) => self.infer.new_dim(),
                                    surface::ArrayExtent::Scalable(expr) => {
                                        self.scalable_extent_outside_simd(expr)
                                    }
                                    surface::ArrayExtent::Expr(expr) => {
                                        let dim = self.eval_extent(expr);
                                        if dim > i64::MAX as u64 {
                                            self.error(
                                                Some(expr.span()),
                                                "tensor extent exceeds the signed 64-bit MLIR dimension limit",
                                            );
                                            Dim::Known(1)
                                        } else {
                                            Dim::Known(dim)
                                        }
                                    }
                                })
                                .collect::<Vec<_>>();
                            (elem, Some(dims))
                        }
                        _ => (self.eval_type(inner), Some(Vec::new())),
                    };
                    self.report_tensor_element(elem, Some(span));
                    if let Some(dims) = dims.as_deref().and_then(known_extents) {
                        self.tcx.mk_tensor(elem, &dims)
                    } else {
                        let shape = match dims {
                            Some(dims) => self.infer.ranked_shape(dims),
                            None => self.infer.new_shape(),
                        };
                        self.infer.new_tensor_ty(elem, shape)
                    }
                }
                _ => {
                    self.error(Some(span), "`Tensor` takes exactly one type argument");
                    self.tcx.mk(TyKind::Bottom)
                }
            };
        }

        if (bare_unshadowed || self.is_core_intrinsic_prefix(&path.segments, "pjrt"))
            && self.sym(key) == "DefaultPlacement"
        {
            if !args.is_empty() {
                self.error(Some(span), "`DefaultPlacement` takes no type arguments");
            }
            return self.tcx.mk(TyKind::DefaultPlacement);
        }
        if (bare_unshadowed || self.is_core_intrinsic_prefix(&path.segments, "pjrt"))
            && self.sym(key) == "DevArray"
        {
            if args.is_empty() || args.len() > 2 {
                self.error(
                    Some(span),
                    "`DevArray` takes an element/shape type and an optional placement type",
                );
                return self.tcx.mk(TyKind::Bottom);
            }
            // `None`: the rank is not known, as in `DevArray<_>`.
            let (elem, dims) = match args[0].kind() {
                TypeKind::TypeInfer => (self.eval_type(&args[0]), None),
                TypeKind::TypeArray(elem, extents) => {
                    let elem = self.eval_type(&elem);
                    let mut dims = Vec::new();
                    for extent in extents {
                        dims.push(match extent {
                            surface::ArrayExtent::Dynamic(_) => {
                                Dim::Known(crate::semi::ty::DYNAMIC_EXTENT)
                            }
                            surface::ArrayExtent::Infer(_) => self.infer.new_dim(),
                            surface::ArrayExtent::Scalable(e) => {
                                self.scalable_extent_outside_simd(&e)
                            }
                            surface::ArrayExtent::Expr(e) => {
                                let n = self.eval_extent(&e);
                                if n > i64::MAX as u64 {
                                    self.error(
                                        Some(e.span()),
                                        "device array extent exceeds i64::MAX",
                                    );
                                }
                                Dim::Known(n.min(i64::MAX as u64))
                            }
                        });
                    }
                    (elem, Some(dims))
                }
                _ => (self.eval_type(&args[0]), Some(Vec::new())),
            };
            if !device_element_supported(elem) {
                self.error(
                    Some(span),
                    "`DevArray` elements must be integer, bool, f16, bf16, f32, or f64 scalars",
                );
            }
            let placement = args.get(1).map(|p| self.eval_type(p));
            if let Some(p) = placement {
                let valid = match *p.kind() {
                    TyKind::DefaultPlacement
                    | TyKind::Generic(_)
                    | TyKind::Assoc { .. }
                    | TyKind::Hole(_)
                    | TyKind::Bottom => true,
                    TyKind::Record { def, args, .. } => {
                        args.is_empty()
                            && self
                                .records
                                .get(&def)
                                .is_some_and(|r| r.placement.is_some())
                    }
                    _ => false,
                };
                if !valid {
                    self.error(
                        Some(span),
                        "`DevArray` placement must be a `#[placement]` marker type",
                    );
                }
            }
            return if let Some(dims) = dims.as_deref().and_then(known_extents) {
                self.tcx.mk_devarray(elem, &dims, placement)
            } else {
                let shape = match dims {
                    Some(dims) => self.infer.ranked_shape(dims),
                    None => self.infer.new_shape(),
                };
                let placement = placement.unwrap_or_else(|| self.tcx.mk(TyKind::DefaultPlacement));
                self.infer.new_devarray_ty(elem, shape, placement)
            };
        }

        // Opaque pointers, `core::ptr::{Ptr, ConstPtr}`, whose bare names are
        // in the prelude, and the address space `core::ptr::Generic`, which
        // is named by its path or through an import.
        let core_ptr = self.is_core_prefix(&path.segments, "ptr");
        let ptr_family = bare_unshadowed || core_ptr;
        if core_ptr && self.sym(key) == "Generic" {
            if !args.is_empty() {
                self.error(Some(span), "`Generic` takes no type arguments");
            }
            return self.tcx.mk(TyKind::GenericAddrSpace);
        }
        if ptr_family && let Some(kind) = crate::semi::ty::PtrKind::parse(self.sym(key)) {
            let name = kind.surface_name();
            return match args {
                [space] => {
                    let space = self.eval_type(space);
                    self.report_ptr_wf(space, kind, Some(span));
                    self.tcx.mk_ptr(space, kind)
                }
                _ => {
                    self.error(
                        Some(span),
                        format!("`{name}` takes exactly one address space argument"),
                    );
                    self.tcx.mk(TyKind::Bottom)
                }
            };
        }

        // Vectors, `core::simd::Simd`, whose bare name is in the prelude. The
        // argument is spelled as an array type and never builds an array.
        if (bare_unshadowed || self.is_core_prefix(&path.segments, "simd"))
            && self.sym(key) == "Simd"
        {
            return self.eval_simd_type(args, span);
        }

        // Nothing else under the reserved `core` package names a type,
        // except a record the loaded `core` interface declares (the
        // `core::pjrt` configuration records, say), which resolves like any
        // extern package's.
        if path.segments.first().map(|&k| self.sym(k)) == Some("core")
            && self.resolve_record_ref(path).is_none()
        {
            let shown = self.path_display(path);
            self.error(
                Some(span),
                format!("the built-in `core` package has no type `{shown}`"),
            );
            return self.tcx.mk(TyKind::Bottom);
        }

        // A user record, resolved to its def — bare in the current module, or
        // module-qualified (`utils::math::Widget`, `root::…`, `super::…`).
        self.eval_record_type_expr(path, args, span, key)
    }

    /// [`arc_inner_rejection`] against this elaborator's record table.
    pub(crate) fn arc_inner_rejection(&self, t: Ty<'tcx>) -> Option<&'static str> {
        arc_inner_rejection(|def| self.records.get(&def).map(|r| r.default_cap), t)
    }

    /// [`array_element_rejection`] against this elaborator's record table.
    pub(crate) fn array_element_rejection(&self, t: Ty<'tcx>) -> Option<&'static str> {
        array_element_rejection(|def| self.records.get(&def).map(|r| r.default_cap), t)
    }

    pub(crate) fn report_tensor_element(&mut self, elem: Ty<'tcx>, span: Option<surface::Span>) {
        if tensor_element_rejection(elem).is_some() {
            self.error(
                span,
                format!(
                    "tensor element type `{}` must be a supported integer, floating-point, or bool scalar",
                    self.ty_display(elem)
                ),
            );
        }
    }

    /// Evaluate an array type (`[f64; 512]`, `[f64; 5, 16, 8]`,
    /// `[f64; ?, 4]`) into a [`TyKind::Array`]. A `?` extent marks the
    /// dimension dynamic ([`DYNAMIC_EXTENT`]): its runtime value travels as
    /// an operand of the constructing intrinsic, not in the type.
    pub(crate) fn eval_array_type(
        &mut self,
        elem: &surface::Type,
        extents: &[surface::ArrayExtent],
        span: surface::Span,
    ) -> Ty<'tcx> {
        if extents.is_empty() {
            return self.tcx.mk(TyKind::Bottom);
        }
        let elem = self.eval_type(elem);
        // Elements are plain scalars or shared rc boxes; anything whose
        // payload would need member-wise treatment through a view stays
        // rejected (a rejection names why).
        if let Some(why) = self.array_element_rejection(elem) {
            self.error(
                Some(span),
                format!(
                    "array element type `{}` is not supported yet ({why}); \
                     elements must be plain scalars or `[shared]` records",
                    self.ty_display(elem)
                ),
            );
        }
        let mut dims = Vec::with_capacity(extents.len());
        // The element-count cap applies to the static factor of the shape;
        // dynamic dimensions are bounded at construction, not here.
        let mut product: u128 = 1;
        for e in extents {
            match e {
                surface::ArrayExtent::Dynamic(_) => {
                    dims.push(Dim::Known(crate::semi::ty::DYNAMIC_EXTENT));
                }
                surface::ArrayExtent::Infer(_) => dims.push(self.infer.new_dim()),
                surface::ArrayExtent::Scalable(e) => {
                    dims.push(self.scalable_extent_outside_simd(e));
                }
                surface::ArrayExtent::Expr(e) => {
                    let extent = self.eval_extent(e);
                    if extent > i64::MAX as u64 {
                        self.error(Some(e.span()), "array extent exceeds i64::MAX");
                    }
                    product = product.saturating_mul(u128::from(extent));
                    dims.push(Dim::Known(extent));
                }
            }
        }
        if product > (1u128 << 32) {
            self.error(Some(span), "array is too large (more than 2^32 elements)");
        }
        if let Some(dims) = known_extents(&dims) {
            self.tcx.mk_array(elem, &dims)
        } else {
            let shape = self.infer.ranked_shape(dims);
            self.infer.new_array_ty(elem, shape)
        }
    }

    /// `T::Name`: the associated type `Name` that a bound of the type
    /// parameter `generic` declares, directly or through its supertraits.
    fn generic_assoc_ty(
        &mut self,
        generic: GenericId,
        name: TokenKey,
        span: surface::Span,
    ) -> Ty<'tcx> {
        let self_ty = self.tcx.mk_generic(generic);
        let declaring = self.generic_trait_candidates(generic, |def| {
            def.assoc_tys.iter().position(|a| a.name == name)
        });
        match declaring[..] {
            [(tid, _)] => {
                let trait_def = self.traits.trait_def(tid).def;
                return self.tcx.mk_assoc(trait_def, name, &[self_ty]);
            }
            [] => self.error(
                Some(span),
                format!(
                    "no associated type `{}` on `{}`: no bound of `{1}` declares it",
                    self.sym(name),
                    self.ty_display(self_ty)
                ),
            ),
            [(a, _), (b, _), ..] => self.error(
                Some(span),
                format!(
                    "multiple bounds of `{}` declare associated type `{}`: `{}` and `{}`",
                    self.ty_display(self_ty),
                    self.sym(name),
                    self.trait_display(a),
                    self.trait_display(b)
                ),
            ),
        }
        self.tcx.mk(TyKind::Bottom)
    }

    /// `Self::Name` in a trait or one of its impls: the trait's own
    /// associated type `Name`, or the type the impl binds it to.
    fn self_assoc_ty(&mut self, name: TokenKey, span: surface::Span) -> Ty<'tcx> {
        if let Some(&(_, ty)) = self.self_assoc_tys.iter().find(|(n, _)| *n == name) {
            return ty;
        }
        self.error(
            Some(span),
            format!("no associated type `{}` on `Self`", self.sym(name)),
        );
        self.tcx.mk(TyKind::Bottom)
    }

    fn eval_simd_type(&mut self, args: &[surface::Type], span: surface::Span) -> Ty<'tcx> {
        let [inner] = args else {
            self.error(
                Some(span),
                "`Simd` takes one argument, the element type and the extents: `Simd<[f32; 4]>`",
            );
            return self.tcx.mk(TyKind::Bottom);
        };
        let (elem, extents) = match inner.kind() {
            TypeKind::TypeArray(elem, extents) => (elem, extents),
            TypeKind::TypeArrayAny(_) => return self.eval_type(inner),
            _ => {
                self.error(
                    Some(span),
                    "`Simd` takes the element type and the extents: `Simd<[f32; 4]>`",
                );
                return self.tcx.mk(TyKind::Bottom);
            }
        };
        let elem = self.eval_type(&elem);
        if let Some(reason) = crate::semi::ty::simd_elem_rejection(elem) {
            self.error(
                Some(span),
                format!(
                    "`{}` cannot be a vector lane ({reason})",
                    self.ty_display(elem)
                ),
            );
            return self.tcx.mk(TyKind::Bottom);
        }
        let mut dims = Vec::with_capacity(extents.len());
        let mut scalable = false;
        for (i, extent) in extents.iter().enumerate() {
            let expr = match extent {
                surface::ArrayExtent::Expr(expr) => expr,
                surface::ArrayExtent::Scalable(expr) => {
                    if i + 1 != extents.len() {
                        self.error(
                            Some(expr.span()),
                            "only the last extent of a vector may be scalable",
                        );
                        return self.tcx.mk(TyKind::Bottom);
                    }
                    scalable = true;
                    expr
                }
                surface::ArrayExtent::Dynamic(_) | surface::ArrayExtent::Infer(_) => {
                    self.error(Some(span), "a vector extent is a positive constant");
                    return self.tcx.mk(TyKind::Bottom);
                }
            };
            let dim = self.eval_extent(expr);
            if dim == 0 || dim > crate::semi::ty::MAX_SIMD_LANES {
                self.error(
                    Some(expr.span()),
                    format!(
                        "a vector extent is between 1 and {}",
                        crate::semi::ty::MAX_SIMD_LANES
                    ),
                );
                return self.tcx.mk(TyKind::Bottom);
            }
            dims.push(dim);
        }
        if dims.iter().product::<u64>() > crate::semi::ty::MAX_SIMD_LANES {
            self.error(
                Some(span),
                format!(
                    "a vector has at most {} lanes",
                    crate::semi::ty::MAX_SIMD_LANES
                ),
            );
            return self.tcx.mk(TyKind::Bottom);
        }
        self.tcx.mk_simd(elem, &dims, scalable)
    }

    /// Report `[n]` in an array or a tensor, and recover as extent 1.
    fn scalable_extent_outside_simd(&mut self, count: &surface::Expr) -> Dim {
        self.error(
            Some(count.span()),
            "only the last extent of a vector may be scalable",
        );
        Dim::Known(1)
    }

    /// Evaluate one array or tensor extent expression as a `u64` constant
    /// ([`Self::eval_const`]). An invalid extent is reported and recovers as
    /// extent 1 (a *dynamic* dimension is spelled `?`, not an expression).
    fn eval_extent(&mut self, e: &surface::Expr) -> u64 {
        let u64_ty = self.tcx.mk_int(IntTy::Unsigned(64));
        match self.eval_const(e, u64_ty) {
            Some(ConstValue::Scalar(ConstScalar::Int(n))) => {
                u64::try_from(&n).expect("a `u64` constant fits `u64`")
            }
            _ => 1,
        }
    }

    fn eval_record_type_expr(
        &mut self,
        path: &surface::Path,
        args: &[surface::Type],
        span: surface::Span,
        key: reussir_syntax::kind::TokenKey,
    ) -> Ty<'tcx> {
        let Some(def) = self.resolve_record_ref(path) else {
            // A private record of a loaded extern package reports access,
            // not absence.
            if let Some(msg) = self.extern_private_msg(path, DefKind::Record) {
                self.error(Some(span), msg);
                return self.tcx.mk(TyKind::Bottom);
            }
            let hint = if path.segments.is_empty() {
                self.record_suggestion(key)
            } else {
                String::new()
            };
            let shown = self.path_display(path);
            self.error(Some(span), format!("unknown type `{shown}`{hint}"));
            return self.tcx.mk(TyKind::Bottom);
        };
        self.record_use(key);
        self.require_bigint(def, Some(span));
        let default_cap = self.records[&def].default_cap;
        let args: Vec<Ty> = args.iter().map(|a| self.eval_type(a)).collect();
        let flex = match default_cap {
            DefaultCap::Value | DefaultCap::Shared => Flexivity::Irrelevant,
            DefaultCap::Regional => Flexivity::Regional,
        };
        let ty = self.record_def_ty(def, &args, flex);
        self.require_record_bounds(ty, Some(span));
        ty
    }

    /// Require the record type `ty`, written at `span`, to satisfy the
    /// bounds on the record's parameters. A batch's impls are not all known
    /// while its declarations are scanned, so those wait for
    /// [`Self::check_pending_record_bounds`].
    pub(super) fn require_record_bounds(&mut self, ty: Ty<'tcx>, span: Option<surface::Span>) {
        if self.records_complete {
            self.report_record_bounds(ty, span);
        } else {
            self.pending_record_bounds
                .push((ty, span, self.current_file));
        }
    }

    pub(super) fn check_pending_record_bounds(&mut self) {
        for (ty, span, file) in std::mem::take(&mut self.pending_record_bounds) {
            self.set_current_file(file);
            self.report_record_bounds(ty, span);
        }
    }

    fn report_record_bounds(&mut self, ty: Ty<'tcx>, span: Option<surface::Span>) {
        let TyKind::Record { def, args, .. } = *ty.kind() else {
            return;
        };
        let Some(record) = self.records.get(&def) else {
            return;
        };
        for bound in self.argument_bounds(&record.ty_params, args) {
            if let Some(reason) = self.bound_failure(&bound) {
                self.error(
                    span,
                    format!("`{}` is ill-formed: {reason}", self.ty_display(ty)),
                );
            }
        }
    }

    /// The bounds `args` must satisfy as the arguments of `generics`. An
    /// argument already reported as an error owes none.
    pub(super) fn argument_bounds(
        &self,
        generics: &[(TokenKey, GenericId)],
        args: &[Ty<'tcx>],
    ) -> Vec<crate::semi::traits::TraitRef<'tcx>> {
        generics
            .iter()
            .zip(args)
            .filter(|(_, arg)| !matches!(arg.kind(), TyKind::Bottom))
            .flat_map(|(&(_, generic), &arg)| {
                self.generic_bounds(generic).iter().map(move |&trait_id| {
                    crate::semi::traits::TraitRef {
                        trait_id,
                        args: vec![arg],
                    }
                })
            })
            .collect()
    }

    /// Evaluate a type that carries a `[flex]` flag (a parameter, return type,
    /// or `let` binding). A regional record refines to `Flex` or `Rigid`.
    pub fn eval_type_flex(&mut self, ty: &surface::Type, is_flex: bool) -> Ty<'tcx> {
        let t = self.eval_type(ty);
        self.refine_flex(t, is_flex)
    }

    /// Refine a regional record's flexivity by a `[flex]` flag.
    pub fn refine_flex(&self, t: Ty<'tcx>, is_flex: bool) -> Ty<'tcx> {
        let refined = if is_flex {
            Flexivity::Flex
        } else {
            Flexivity::Rigid
        };
        match t.kind() {
            TyKind::Record {
                def,
                args,
                flex: Flexivity::Regional,
            } => self.tcx.mk_record(*def, args, refined),
            TyKind::Nullable(inner) => {
                if let TyKind::Record {
                    def,
                    args,
                    flex: Flexivity::Regional,
                } = inner.kind()
                {
                    let inner = self.tcx.mk_record(*def, args, refined);
                    self.tcx.mk_nullable(inner)
                } else {
                    t
                }
            }
            _ => t,
        }
    }

    /// Freeze a value escaping a region: peel any `Nullable` wrapper and turn a
    /// `Flex` (or still-unpinned `Regional`) record *head* into `Rigid`, the
    /// materializable frozen form.
    ///
    /// It re-colors only the head (through `Nullable` wrappers); it does *not*
    /// descend into a record's fields or type arguments. That is sound, not a
    /// shortcut: a `[field]` link is colored `Regional` (= inherit the
    /// container's flexivity), never independently `Flex`, so once the head is
    /// `Rigid` every link reads as frozen. The other field kinds — primitive,
    /// shared/value rc (`Irrelevant`), already-rigid rc — are flex-invariant.
    pub fn freeze_region(&self, t: Ty<'tcx>) -> Ty<'tcx> {
        match t.kind() {
            TyKind::Record {
                def,
                args,
                flex: Flexivity::Regional | Flexivity::Flex,
            } => self.tcx.mk_record(*def, args, Flexivity::Rigid),
            TyKind::Nullable(inner) => {
                let inner = self.freeze_region(*inner);
                self.tcx.mk_nullable(inner)
            }
            _ => t,
        }
    }
}

/// Is `t` *concretely* a non-pointer-like type — i.e. one that cannot be the
/// inner of a `Nullable` (which needs a pointer-like inner to encode the null
/// case)? Conservative: only the by-value scalars and a nested `Nullable` are
/// rejected; `Record`/`Closure`/`Array`/`Cell` are valid inners, and
/// `Generic`/`Hole`/`Bottom` are deferred (resolved/checked later) so this never
/// reports a false positive on a not-yet-ground type.
/// Whether `t` qualifies as an array element on the scalar side: a plain
/// scalar, or a generic/hole deferred to the monomorphization-time check.
pub(crate) fn is_plain_scalar_or_deferred(t: Ty<'_>) -> bool {
    matches!(
        t.kind(),
        TyKind::Int(_)
            | TyKind::Fp(_)
            | TyKind::Bool
            | TyKind::Char
            | TyKind::Generic(_)
            | TyKind::Assoc { .. }
            | TyKind::Hole(_)
            | TyKind::Bottom
    )
}

/// Why `t` cannot be an array element, or `None` when it can: a plain
/// scalar, a shared rc box — a `[shared]` record (struct or enum), whose
/// payload slot is one pointer the acquire/drop expansions already walk — or
/// a `Nat`/`Int`, whose slot is one integer handle they retain and release.
/// The `Arc` coloring of a shared record or of a `Nat`/`Int` is the same
/// slot with an atomic count. Value records (member-wise rc traffic through
/// a view), regional records (region lifetimes), cells, closures, and nested
/// arrays stay rejected. Generic/hole/bottom defer to the
/// monomorphization-time check, exactly like [`arc_inner_rejection`].
pub fn array_element_rejection<'tcx>(
    cap_of: impl FnOnce(DefId) -> Option<DefaultCap>,
    t: Ty<'tcx>,
) -> Option<&'static str> {
    if is_plain_scalar_or_deferred(t) {
        return None;
    }
    match t.kind() {
        TyKind::BigInt(_) => None,
        TyKind::Record { def, flex, .. } => match flex {
            Flexivity::Flex | Flexivity::Rigid => Some("a regional record"),
            _ => match cap_of(*def) {
                Some(DefaultCap::Shared) | None => None,
                Some(DefaultCap::Value) => Some("a `[value]` record"),
                Some(DefaultCap::Regional) => Some("a `[regional]` record"),
            },
        },
        TyKind::Arc(inner) => match inner.kind() {
            // Generic, associated, hole, and error-recovery types defer to
            // monomorphization or avoid secondary errors.
            TyKind::BigInt(_)
            | TyKind::Generic(_)
            | TyKind::Assoc { .. }
            | TyKind::Hole(_)
            | TyKind::Bottom => None,
            TyKind::Record { def, flex, .. } => match flex {
                Flexivity::Flex | Flexivity::Rigid => Some("an `Arc` of a regional record"),
                _ => match cap_of(*def) {
                    Some(DefaultCap::Shared) | None => None,
                    Some(DefaultCap::Value) => Some("an `Arc` of a `[value]` record"),
                    Some(DefaultCap::Regional) => Some("an `Arc` of a `[regional]` record"),
                },
            },
            TyKind::Array { .. } => Some("an `Arc` of a nested array"),
            TyKind::DevArray { .. } => Some("an `Arc` of a device array"),
            TyKind::Closure { .. } => Some("an `Arc` of a closure"),
            _ => Some("an unsupported `Arc` element"),
        },
        TyKind::Cell { .. } => Some("a cell"),
        TyKind::Tuple(_) => {
            Some("an inline tuple (arrays currently require scalar or shared-record elements)")
        }
        TyKind::Closure { .. } => Some("a closure"),
        TyKind::Array { .. } => Some("a nested rc array"),
        TyKind::DevArray { .. } => Some("a device array"),
        TyKind::Tensor { .. } => Some("a tensor"),
        TyKind::Token | TyKind::Future(_) => Some("a kernel SSA value"),
        TyKind::Str => Some("a string"),
        _ => Some("not a scalar or `[shared]` record"),
    }
}

/// Why `t` cannot be the inner of an `Arc`, or `None` when it can — a shared
/// rc box: a `[shared]` record, an array, or a closure — or when the answer
/// must wait (generic/hole/bottom). `cap_of` looks up a record's default
/// capability; an unknown record defers rather than rejecting. Shared between
/// `ty_eval` (a concrete annotation) and monomorphization (the deferred half:
/// a generic inner is first grounded by an instantiation, e.g. a trampoline's
/// explicit type arguments).
/// Why `t` cannot be the element of an `Atomic` cell, or `None` when it can
/// (or when it is a generic/hole, deferred to the monomorphization
/// backstop): the dialect stores the element as an inline atomic scalar, so
/// only integer and floating-point primitives qualify (every supported fp
/// width is a power of two).
pub fn atomic_cell_element_rejection(t: Ty<'_>) -> Option<&'static str> {
    match *t.kind() {
        TyKind::Int(IntTy::Signed(w) | IntTy::Unsigned(w)) => {
            if w.is_power_of_two() && w >= 8 {
                None
            } else {
                Some("an integer whose width is not a power of two of at least 8 bits")
            }
        }
        TyKind::Fp(_) => None,
        TyKind::Generic(_) | TyKind::Assoc { .. } | TyKind::Hole(_) | TyKind::Bottom => None,
        TyKind::Bool => Some("`bool` (use an 8-bit integer)"),
        TyKind::Char => Some("`char` (use a 32-bit integer)"),
        _ => Some("not an integer or floating-point primitive"),
    }
}

/// Why `t` cannot sit in a lock-guarded cell's slot, or `None` when it can
/// (or when the answer waits for monomorphization): the slot is a memref
/// element, so it stores a primitive or an rc pointer — inline aggregates
/// and nullable wrappers do not qualify. (The `Sync` element bound is
/// checked separately; this is only the storage-shape half.)
/// Inline tuple slots are immutable values. Live regional references cannot
/// be stored in them; deferred generic slots are checked again after grounding.
pub fn tuple_element_rejection(ty: Ty<'_>) -> Option<&'static str> {
    let unfrozen = match ty.kind() {
        TyKind::Record {
            flex: Flexivity::Flex | Flexivity::Regional,
            ..
        } => true,
        TyKind::Nullable(inner) => tuple_element_rejection(*inner).is_some(),
        TyKind::Tuple(fields) => fields.iter().any(|&t| tuple_element_rejection(t).is_some()),
        _ => false,
    };
    unfrozen.then_some("a tuple cannot store an unfrozen regional value; freeze the element before constructing the tuple")
}

pub fn lock_cell_slot_rejection<'tcx>(
    cap_of: impl FnOnce(DefId) -> Option<DefaultCap>,
    t: Ty<'tcx>,
) -> Option<&'static str> {
    match *t.kind() {
        TyKind::Record { def, .. } => match cap_of(def) {
            Some(DefaultCap::Value) => {
                Some("a `[value]` record, which is stored inline rather than as a pointer")
            }
            _ => None,
        },
        TyKind::Tuple(_) => {
            Some("an inline tuple, which is stored inline rather than as a pointer")
        }
        TyKind::Nullable(_) => Some("a nullable, whose null case has no pointer to store"),
        TyKind::Str => Some("a `str`"),
        TyKind::Unit => Some("the unit type"),
        _ => None,
    }
}

/// Whether an object intrinsic must reject this type; generic operands defer
/// until monomorphization. Inline values have no reference count of their own.
pub fn object_operand_rejection(
    cap_of: impl Fn(DefId) -> Option<DefaultCap>,
    ty: Ty<'_>,
    op: crate::intrinsic::ObjectFn,
) -> Option<&'static str> {
    match *ty.kind() {
        TyKind::Arc(inner) => object_operand_rejection(cap_of, inner, op),
        TyKind::Cell { .. } => None,
        TyKind::Record {
            def,
            flex: Flexivity::Rigid,
            ..
        } if cap_of(def) == Some(DefaultCap::Regional) => (op
            == crate::intrinsic::ObjectFn::IsUnique)
            .then_some("uniqueness is not defined for frozen regional objects"),
        TyKind::BigInt(_) => Some("a built-in integer handle"),
        TyKind::Tensor { .. } | TyKind::Future(_) | TyKind::Token => {
            Some("a scope-confined kernel SSA value")
        }
        _ => arc_inner_rejection(cap_of, ty),
    }
}

/// Why a value of `ty` cannot be read or written through a pointer, or
/// `None` when it can: the accessed types are the integers, the
/// floating-point numbers, `bool`, `char`, the pointers themselves, and
/// vectors of those lanes.
/// Generic types defer to monomorphization.
pub fn ptr_pointee_rejection(ty: Ty<'_>) -> Option<&'static str> {
    match ty.kind() {
        TyKind::Int(_)
        | TyKind::Fp(_)
        | TyKind::Bool
        | TyKind::Char
        | TyKind::Ptr { .. }
        | TyKind::Simd { .. }
        | TyKind::Generic(_)
        | TyKind::Assoc { .. }
        | TyKind::Hole(_)
        | TyKind::Bottom => None,
        _ => Some("not an integer, a floating-point number, `bool`, `char`, a pointer or a vector"),
    }
}

pub fn arc_inner_rejection<'tcx>(
    cap_of: impl FnOnce(DefId) -> Option<DefaultCap>,
    t: Ty<'tcx>,
) -> Option<&'static str> {
    match t.kind() {
        TyKind::Record { def, .. } => match cap_of(*def) {
            Some(DefaultCap::Shared) | None => None,
            Some(DefaultCap::Value) => Some("a `[value]` record"),
            Some(DefaultCap::Regional) => Some("a `[regional]` record"),
        },
        // An array or a closure is one shared rc box exactly like a
        // `[shared]` record, so it takes the atomic coloring the same way.
        TyKind::Array { .. } | TyKind::DevArray { .. } | TyKind::Closure { .. } => None,
        // A built-in integer is a counted handle of its own: `Arc<Nat>` is
        // the same integer with an atomically counted heap representation.
        TyKind::BigInt(_) => None,
        TyKind::Tensor { .. } => Some("a tensor is scope-confined and cannot be arc'd"),
        TyKind::Future(_) | TyKind::Token => {
            Some("a kernel SSA value is scope-confined and cannot be arc'd")
        }
        TyKind::Generic(_) | TyKind::Assoc { .. } | TyKind::Hole(_) | TyKind::Bottom => None,
        // A cell is a shared box too, but synchronization is the cell's own
        // axis (plain vs exclusive, and the atomic flavor at the MLIR level)
        // — `Arc` must not stack a second discipline on top.
        TyKind::Cell { .. } => Some("a cell"),
        TyKind::Arc(_) => Some("already an `Arc`"),
        TyKind::Nullable(_) => Some("a nullable"),
        // Scalars, `str`, unit: not rc-managed boxes at all.
        _ => Some("not an rc box"),
    }
}

pub(super) fn is_concretely_non_pointer(t: Ty<'_>) -> bool {
    matches!(
        t.kind(),
        TyKind::Tuple(_)
            | TyKind::Token
            | TyKind::Future(_)
            | TyKind::Tensor { .. }
            | TyKind::DefaultPlacement
            | TyKind::GenericAddrSpace
            // An opaque pointer may itself be null, leaving no niche.
            | TyKind::Ptr { .. }
            | TyKind::Int(_)
            | TyKind::Fp(_)
            | TyKind::Bool
            | TyKind::Str
            | TyKind::Char
            | TyKind::Unit
            | TyKind::Nullable(_)
    )
}

//===------------------------------------------------------------------===//
// Structural `Sync` over the elaborator's tables
//===------------------------------------------------------------------===//

/// [`SyncEnv`] over the elaborator: record capabilities from the collected
/// table, member types instantiated through the inference context.
pub(crate) struct ElabSyncEnv<'e, 'a, 'tcx> {
    pub el: &'e Elaborator<'a, 'tcx>,
}

impl<'tcx> SyncEnv<'tcx> for ElabSyncEnv<'_, '_, 'tcx> {
    fn default_cap(&self, def: DefId) -> Option<DefaultCap> {
        self.el.records.get(&def).map(|r| r.default_cap)
    }

    fn members(&self, def: DefId, args: &'tcx [Ty<'tcx>]) -> Option<Vec<(String, Ty<'tcx>)>> {
        let rec = self.el.records.get(&def)?;
        let fields = rec.fields.as_ref()?;
        let inst = Instantiation::from_pairs(
            rec.ty_params
                .iter()
                .map(|(_, g)| *g)
                .zip(args.iter().copied()),
        );
        let subst = |t: Ty<'tcx>| self.el.infer.instantiate_ty(t, &inst);
        Some(match fields {
            RecordFields::Named(fs) => fs
                .iter()
                .map(|(n, t, _, _)| (self.el.sym(*n).to_owned(), subst(*t)))
                .collect(),
            RecordFields::Unnamed(fs) => fs
                .iter()
                .enumerate()
                .map(|(i, (t, _, _))| (i.to_string(), subst(*t)))
                .collect(),
            RecordFields::Variants(vs) => vs
                .iter()
                .flat_map(|v| {
                    let vname = self.el.sym(v.name);
                    v.fields
                        .iter()
                        .enumerate()
                        .map(move |(i, t)| (format!("{vname}.{i}"), *t))
                })
                .map(|(label, t)| (label, subst(t)))
                .collect(),
            // The foreign payload is invisible; `foreign` refutes before
            // members are ever consulted.
            RecordFields::Unit | RecordFields::Opaque => Vec::new(),
        })
    }

    fn foreign(&self, def: DefId) -> bool {
        self.el.records.get(&def).is_some_and(|r| r.ffi.is_some())
    }

    fn record_name(&self, def: DefId) -> Option<String> {
        let record = self.el.records.get(&def)?;
        Some(self.el.sym(record.name).to_owned())
    }
}

impl<'a, 'tcx> Elaborator<'a, 'tcx> {
    /// The type at which a member of type `ty` is read, matched and
    /// constructed through an `Arc` box. A member that lifts has its `Arc`
    /// form, also below `Nullable`. The declaration does not change: the
    /// atomic box gives its kind to each link below it
    /// (*agentic-note*: design-thread-safety-s3-5).
    pub(crate) fn arc_member_ty(&mut self, ty: Ty<'tcx>, span: Option<surface::Span>) -> Ty<'tcx> {
        let ty = self.infer.shallow_resolve(ty);
        match *ty.kind() {
            TyKind::Nullable(inner) => {
                let lifted = self.arc_member_ty(inner, span);
                if lifted == inner {
                    ty
                } else {
                    self.tcx.mk_nullable(lifted)
                }
            }
            // The member is used as written here. Inference must not give
            // it a type that lifts: see `check_arc_member_holes`.
            TyKind::Hole(_) => {
                self.fulfill.arc_member_holes.push((ty, span));
                ty
            }
            _ if lifts_below_arc(&ElabSyncEnv { el: self }, ty) => self.tcx.mk_arc(ty),
            _ => ty,
        }
    }

    /// Report each member that was used through an `Arc` box before
    /// inference gave it a type that lifts. The use had the type as written,
    /// and the box has the member in its `Arc` form.
    pub(crate) fn check_arc_member_holes(&mut self) {
        let mut reported = rustc_hash::FxHashSet::default();
        for (hole, span) in std::mem::take(&mut self.fulfill.arc_member_holes) {
            let mut ty = self.infer.resolve(hole);
            while let TyKind::Nullable(inner) = *ty.kind() {
                ty = inner;
            }
            if lifts_below_arc(&ElabSyncEnv { el: self }, ty) && reported.insert(hole) {
                let shown = self.ty_display(ty);
                self.error(
                    span,
                    format!(
                        "type annotations needed: the type of a member was not known where \
                         it was used through an `Arc`, and it is inferred to be `{shown}`\n\
                         note: below an `Arc`, a member of type `{shown}` is lifted to its \
                         `Arc` form, `Arc<{shown}>`; write the type argument of the type \
                         below the `Arc` so that the member type is known at this use"
                    ),
                );
            }
        }
    }

    /// Report an ill-formed `Arc<inner>` whose kind is admissible but whose
    /// contents are not `Sync`. Call only where records are complete (the
    /// post-populate sweep and body checking); a blocked verdict defers to
    /// the monomorphization backstop.
    /// Report an ill-formed cell type per its kind's element bound
    /// (thread-safety design §4.2). `Atomic` demands an integer or
    /// floating-point primitive; the lock-guarded kinds demand a
    /// pointer-or-primitive slot shape and a `Sync` element. Concrete
    /// violations report here; generic elements defer to the
    /// monomorphization backstop. Plain and exclusive cells have no bound.
    pub(crate) fn report_cell_wf(
        &mut self,
        elem: Ty<'tcx>,
        kind: crate::semi::ty::CellKind,
        span: Option<surface::Span>,
    ) {
        use crate::semi::traits::sync::sync_verdict;
        use crate::semi::ty::CellKind;
        if crate::semi::ctxt::contains_kernel_value(elem) {
            self.error(span, "a cell cannot contain a scope-confined kernel value");
            return;
        }
        match kind {
            CellKind::Plain | CellKind::Exclusive => {}
            CellKind::Atomic => {
                if let Some(what) = atomic_cell_element_rejection(elem) {
                    self.error(
                        span,
                        format!(
                            "`Atomic<{}>` is ill-formed: the element is {what}",
                            self.ty_display(elem)
                        ),
                    );
                }
            }
            CellKind::Mutex | CellKind::Flatlock | CellKind::Rwlock => {
                let name = kind.surface_name();
                if let Some(what) = lock_cell_slot_rejection(
                    |def| self.records.get(&def).map(|r| r.default_cap),
                    elem,
                ) {
                    self.error(
                        span,
                        format!(
                            "`{name}<{}>` is ill-formed: the element is {what}",
                            self.ty_display(elem)
                        ),
                    );
                    return;
                }
                if let SyncVerdict::NotSync(w) = sync_verdict(&ElabSyncEnv { el: self }, elem) {
                    let note = self.sync_repair_note(&w);
                    self.error(
                        span,
                        format!(
                            "`{name}<{}>` is ill-formed: {}; the element of a \
                             lock-guarded cell must be `Sync` — the lock protects \
                             the stored slot, while clones of the element leave \
                             the critical section{note}",
                            self.ty_display(elem),
                            w.describe()
                        ),
                    );
                }
            }
        }
    }

    /// Report a pointer type whose address space is not an `AddrSpace`. An
    /// address space still being inferred is decided by what it unifies with.
    /// The generic address space is one by definition, which `core` relies
    /// on in signatures elaborated before its own `impl` is.
    pub(crate) fn report_ptr_wf(
        &mut self,
        space: Ty<'tcx>,
        kind: crate::semi::ty::PtrKind,
        span: Option<surface::Span>,
    ) {
        use crate::semi::traits::{Obligation, SelectCtxt, TraitRef};
        if matches!(
            space.kind(),
            TyKind::Hole(_) | TyKind::Bottom | TyKind::GenericAddrSpace
        ) {
            return;
        }
        let goal = Obligation::Trait(TraitRef {
            trait_id: self.lang.addr_space,
            args: vec![space],
        });
        if SelectCtxt::new(&self.traits, self.tcx, &self.generics)
            .select(&goal)
            .is_err()
        {
            self.error(
                span,
                format!(
                    "`{}<{}>` is ill-formed: `{1}` does not implement `AddrSpace`",
                    kind.surface_name(),
                    self.ty_display(space)
                ),
            );
        }
    }

    pub(crate) fn report_arc_wf(&mut self, inner: Ty<'tcx>, span: Option<surface::Span>) {
        if self.arc_inner_rejection(inner).is_some() {
            // The kind gate owns this error at its own site.
            return;
        }
        if let SyncVerdict::NotSync(w) = wf_arc(&ElabSyncEnv { el: self }, inner) {
            let note = self.sync_repair_note(&w);
            self.error(
                span,
                format!(
                    "`Arc<{}>` is ill-formed: {}; every member of an `Arc` inner must be \
                     `Sync`{note}",
                    self.ty_display(inner),
                    w.describe()
                ),
            );
        }
    }

    /// The note line that tells the repair of a `!Sync` leaf, or nothing if
    /// no repair exists.
    fn sync_repair_note(&self, witness: &crate::semi::traits::sync::Witness<'tcx>) -> String {
        witness
            .repair(|ty| self.ty_display(ty))
            .map_or_else(String::new, |repair| format!("\nnote: {repair}"))
    }

    /// Walk a signature or member type and wf-check every `Arc` node inside
    /// it. Function prototypes are scanned before record fields populate, so
    /// their annotation-site checks blocked; the post-populate sweep re-runs
    /// them through this walker (mono's `check_arc_inners` is the ground
    /// backstop for what still blocks here, e.g. generic inners).
    pub(crate) fn sweep_arc_wf(&mut self, ty: Ty<'tcx>, span: Option<surface::Span>) {
        match *ty.kind() {
            TyKind::DevArray {
                elem, placement, ..
            } => {
                self.sweep_arc_wf(elem, span);
                self.sweep_arc_wf(placement, span);
            }
            TyKind::Arc(inner) => {
                self.report_arc_wf(inner, span);
                self.sweep_arc_wf(inner, span);
            }
            TyKind::Record { args, .. } | TyKind::Tuple(args) => {
                for &arg in args {
                    self.sweep_arc_wf(arg, span);
                }
            }
            TyKind::Closure { params, ret } => {
                for &p in params {
                    self.sweep_arc_wf(p, span);
                }
                self.sweep_arc_wf(ret, span);
            }
            TyKind::Nullable(inner) => self.sweep_arc_wf(inner, span),
            TyKind::Cell { elem, kind } => {
                self.report_cell_wf(elem, kind, span);
                self.sweep_arc_wf(elem, span);
            }
            TyKind::Future(ps) => {
                for &p in ps {
                    if future_payload_rejection(p).is_some() {
                        self.error(span, "`Future` payload must be a Tensor type");
                    }
                    self.sweep_arc_wf(p, span);
                }
            }
            TyKind::Array { elem, .. } | TyKind::Tensor { elem, .. } => {
                self.sweep_arc_wf(elem, span)
            }
            TyKind::ConstSeq(elem) => {
                self.report_const_seq_wf(elem, span);
                self.sweep_arc_wf(elem, span);
            }
            _ => {}
        }
    }

    /// Report an ill-formed `ConstSeq<elem>`: the element must be a constant
    /// type ([`Elaborator::check_const_ty`]), which needs record members, so
    /// this runs once they populate (like [`Self::report_cell_wf`]). A
    /// generic part defers the check to monomorphization. An element that is
    /// itself a sequence is reported by that sequence's own check.
    pub(crate) fn report_const_seq_wf(&mut self, elem: Ty<'tcx>, span: Option<surface::Span>) {
        if matches!(elem.kind(), TyKind::ConstSeq(_)) {
            return;
        }
        if let Err(part) = self.check_const_ty(elem)
            && !matches!(
                part.ty.kind(),
                TyKind::Generic(_) | TyKind::Assoc { .. } | TyKind::Hole(_) | TyKind::Bottom
            )
        {
            let found = self.non_const_ty_display(elem, &part);
            self.error(
                span,
                format!(
                    "`ConstSeq` requires a constant element type ({}), found {found}",
                    crate::semi::const_eval::CONST_TYS
                ),
            );
        }
    }
}

pub(super) const ANY_EXTENTS_OUTSIDE_BUILTIN_IMPL: &str = "the extents can be left out with `..` \
     only in the target of a builtin impl for vectors: `impl Add for Simd<[T; ..]>`";

/// Collect each `_` recursively, including those hidden in function types,
/// structural products, and applications of named type formers.
fn inferred_spans(ty: &surface::Type, out: &mut Vec<surface::Span>) {
    match ty.kind() {
        TypeKind::TypeArray(elem, extents) => {
            inferred_spans(&elem, out);
            out.extend(extents.iter().filter_map(|extent| match extent {
                surface::ArrayExtent::Infer(span) => Some(*span),
                _ => None,
            }));
        }
        TypeKind::TypeTuple(fields) => {
            for field in fields {
                inferred_spans(&field, out);
            }
        }
        TypeKind::TypeExpr(_, args) => {
            for arg in args {
                inferred_spans(&arg, out);
            }
        }
        TypeKind::TypeArrow(args, ret) => {
            for arg in args {
                inferred_spans(&arg, out);
            }
            inferred_spans(&ret, out);
        }
        TypeKind::TypeArrayAny(elem) => inferred_spans(&elem, out),
        TypeKind::TypeInfer => out.push(ty.span()),
        TypeKind::TypeIntegral(_)
        | TypeKind::TypeFp(_)
        | TypeKind::TypeBool
        | TypeKind::TypeStr
        | TypeKind::TypeChar
        | TypeKind::TypeUnit => {}
    }
}

/// Preserve the canonical type representation for fully specified shapes.
/// Inference dimensions live only in InferCtxt; they are never encoded as a
/// special integer extent or confused with the runtime dynamic marker.
fn known_extents(dims: &[Dim]) -> Option<Vec<u64>> {
    dims.iter()
        .map(|dim| match dim {
            Dim::Known(value) => Some(*value),
            _ => None,
        })
        .collect()
}

/// PJRT scalar dtypes supported by the frontend. Generic elements are checked after substitution.
pub fn device_element_supported(ty: Ty<'_>) -> bool {
    matches!(
        ty.kind(),
        TyKind::Int(IntTy::Signed(8 | 16 | 32 | 64) | IntTy::Unsigned(8 | 16 | 32 | 64))
            | TyKind::Bool
            | TyKind::Fp(
                crate::semi::ty::FpTy::Ieee(16 | 32 | 64) | crate::semi::ty::FpTy::BFloat16
            )
            | TyKind::Generic(_)
            | TyKind::Assoc { .. }
            | TyKind::Hole(_)
            | TyKind::Bottom
    )
}

/// StableHLO futures contain ranked tensors, never tokens, futures, or host
/// values. Generic payloads defer this obligation until substitution.
pub fn future_payload_rejection(payload: Ty<'_>) -> Option<&'static str> {
    match payload.kind() {
        TyKind::Tensor { .. }
        | TyKind::Generic(_)
        | TyKind::Assoc { .. }
        | TyKind::Hole(_)
        | TyKind::Bottom => None,
        _ => Some("future payload must be a Tensor type"),
    }
}

/// Tensor elements have a native numeric MLIR representation. Unknown generic
/// elements are checked again after substitution; pointers and aggregates never
/// become tensor elements.
pub fn tensor_element_rejection(elem: Ty<'_>) -> Option<&'static str> {
    match elem.kind() {
        TyKind::Int(IntTy::Signed(8 | 16 | 32 | 64) | IntTy::Unsigned(8 | 16 | 32 | 64))
        | TyKind::Bool
        | TyKind::Fp(FpTy::Ieee(16 | 32 | 64) | FpTy::BFloat16)
        | TyKind::Generic(_)
        | TyKind::Assoc { .. }
        | TyKind::Hole(_)
        | TyKind::Bottom => None,
        _ => Some("a supported integer, floating-point, or bool scalar is required"),
    }
}

/// Types that can cross an internal kernel/helper boundary. Unknown generic
/// arguments are checked again after specialization; host resources never
/// acquire kernel semantics through an identity function. Keep this exhaustive
/// so adding an SSA type requires an explicit decision here.
pub fn kernel_type_rejection(ty: Ty<'_>) -> Option<&'static str> {
    match *ty.kind() {
        TyKind::Tuple(fields) => fields.iter().find_map(|&f| kernel_type_rejection(f)),
        TyKind::Token => None,
        TyKind::Future(payloads) => {
            if payloads.is_empty() {
                Some("Future requires one or more Tensor payloads")
            } else {
                payloads.iter().find_map(|&payload| {
                    future_payload_rejection(payload).or_else(|| kernel_type_rejection(payload))
                })
            }
        }
        TyKind::Tensor { elem, dims } => {
            if dims
                .iter()
                .any(|&d| d != crate::semi::ty::DYNAMIC_EXTENT && d > i64::MAX as u64)
            {
                Some("tensor dimensions must fit signed 64-bit MLIR extents")
            } else {
                tensor_element_rejection(elem)
            }
        }
        TyKind::Int(_) | TyKind::Fp(_) | TyKind::Bool => tensor_element_rejection(ty),
        TyKind::Unit
        | TyKind::Generic(_)
        | TyKind::Assoc { .. }
        | TyKind::Hole(_)
        | TyKind::Bottom => None,
        TyKind::Record { .. }
        | TyKind::BigInt(_)
        | TyKind::Str
        | TyKind::Char
        | TyKind::Closure { .. }
        | TyKind::Array { .. }
        | TyKind::DefaultPlacement
        | TyKind::DevArray { .. }
        | TyKind::Cell { .. }
        | TyKind::Nullable(_)
        | TyKind::ConstSeq(_)
        | TyKind::Ptr { .. }
        | TyKind::GenericAddrSpace
        | TyKind::Simd { .. }
        | TyKind::Arc(_) => Some(
            "kernel values must be tensors, futures, tokens, supported numeric/bool scalars, or unit",
        ),
    }
}

#[cfg(test)]
mod dimension_annotation_tests {
    use super::*;

    #[test]
    fn local_dimension_annotations_elaborate_without_exporting_holes() {
        let source =
            include_str!("../../../../tests/integration/frontend/shape_annotation_types.rr");
        crate::with_tcx(|tcx| {
            let interner = std::sync::Arc::new(reussir_syntax::new_threaded_interner());
            let parsed = reussir_syntax::parse_with_interner(source, interner.clone());
            assert!(parsed.ok(), "{:?}", parsed.errors);
            let program = surface::program(&parsed.root);
            let elab = crate::semi::elaborate(tcx, &program, &interner);
            assert!(!elab.has_errors(), "{:#?}", elab.reports);
        });
    }

    #[test]
    fn declaration_holes_are_found_inside_all_type_constructors() {
        let source =
            "fn f(x: (Tensor<[f32; _, ?]>, ([i32; _],) -> DevArray<[f32; 4, _], _>, L<L<_>>)) {}";
        let parsed = reussir_syntax::parse(source);
        assert!(parsed.ok(), "{:?}", parsed.errors);
        let program = surface::program(&parsed.root);
        let surface::StmtKind::Function(function) = program[0].kind() else {
            panic!("expected function");
        };
        let mut holes = Vec::new();
        inferred_spans(&function.params[0].1, &mut holes);
        assert_eq!(holes.len(), 5);
        for span in holes {
            assert_eq!(&source[span.start as usize..span.end as usize], "_");
        }
    }

    #[test]
    fn runtime_dimensions_and_fixed_shapes_are_valid_declaration_syntax() {
        let source = "fn f(x: (Tensor<[f32; ?, 4]>, [i32; 2], DevArray<[f32; ?, ?]>)) {}";
        let parsed = reussir_syntax::parse(source);
        assert!(parsed.ok(), "{:?}", parsed.errors);
        let program = surface::program(&parsed.root);
        let surface::StmtKind::Function(function) = program[0].kind() else {
            panic!("expected function");
        };
        let mut holes = Vec::new();
        inferred_spans(&function.params[0].1, &mut holes);
        assert!(holes.is_empty());
    }
}
