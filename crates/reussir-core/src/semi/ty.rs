//! The type representation, interned for O(1) comparison.
//!
//! Every type node is hash-consed into a bump arena ([`TyCtxt`]), so a [`Ty`] is
//! just a pointer and equality/hashing are by identity. Two structurally equal
//! types are the *same* handle, which makes the unifier's equality checks and
//! the instance database's self-type matching pointer comparisons.
//!
//! [`TyKind::Generic`] is a rigid type parameter in scope; [`TyKind::Hole`] is a
//! unification variable (see [`crate::semi::infer`]). The arena lifetime `'tcx` brands
//! every handle, so no type can escape the [`stumpalo::Arena::with_scope`] that
//! created it.
//!
//! Sketch: this is specifically the *Semi*-phase type (it carries generics and
//! holes). The monomorphized *Full* type is a different representation; see the
//! crate-root note about the eventual `semi::`/`full::` split.

use std::cell::RefCell;
use std::fmt;
use std::hash::{Hash, Hasher};
use std::ptr;

use reussir_syntax::kind::TokenKey;
use rustc_hash::FxHashMap;
use serde::{Deserialize, Serialize};
use smallvec::SmallVec;
use stumpalo::ArenaRef;

use crate::semi::traits::{ImplId, TraitId};

/// Identifies a resolved top-level item (a record or function). Globally unique
/// and path-aware (see [`crate::semi::resolve`]); two same-named records in
/// different modules get distinct `DefId`s, hence distinct nominal types.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug, PartialOrd, Ord)]
pub struct DefId(pub u32);

/// Identifies a rigid type parameter (`<T>`) in scope.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug, PartialOrd, Ord)]
pub struct GenericId(pub u32);

/// Identifies a unification variable.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug, PartialOrd, Ord)]
pub struct HoleId(pub u32);

/// The bit of an id that comes from the interface of a different package.
const EXTERN: u32 = 1 << 31;

/// Give each id type two groups of numbers. The numbers of this package have no
/// gaps. The numbers of the other packages are in the order in which a session
/// asks for the items, so an output must not depend on them.
macro_rules! extern_ids {
    ($($id:ident),*) => {$(
        impl $id {
            /// Whether the id comes from the interface of a different package.
            pub fn is_extern(self) -> bool {
                self.0 & EXTERN != 0
            }

            pub(in crate::semi) fn from_extern(index: usize) -> Self {
                let index = u32::try_from(index).ok().filter(|index| index & EXTERN == 0);
                Self(index.expect("a session uses less than 2^31 extern items") | EXTERN)
            }

            /// The position in the table of the items of all other packages.
            pub(in crate::semi) fn extern_index(self) -> usize {
                debug_assert!(self.is_extern());
                (self.0 & !EXTERN) as usize
            }
        }
    )*};
}

extern_ids!(DefId, GenericId, TraitId, ImplId);

/// The sentinel marking a dynamic dimension in an array or tensor shape
/// (`[f64; ?, 4]`) — the extent is a runtime value carried by the
/// constructing intrinsic, not by the type. This frontend `~0` encoding must
/// be translated to MLIR's dynamic sentinel during type lowering. A static
/// extent cannot collide with it: the host-array element-count cap and tensor
/// signed-dimension limit reject it.
pub const DYNAMIC_EXTENT: u64 = u64::MAX;

/// Whether a shape has any dynamic dimension.
pub fn has_dynamic_extent(dims: &[u64]) -> bool {
    dims.contains(&DYNAMIC_EXTENT)
}

/// The per-use *flexivity* a value carries — its regional memory coloring:
/// `Flex` is mutable but cannot be materialized out of its region, `Rigid` is
/// immutable but materializable (the frozen form that escapes a region),
/// `Regional` is the unrefined regional form, and `Irrelevant` is the
/// non-regional default.
///
/// This names the regional-coloring axis **only**; it is deliberately *not*
/// called a "capability", to keep it distinct from rc-management (value vs
/// shared vs regional, decided per record from its declaration). The two
/// interact in exactly one place — a region-managed record needs rc only when
/// its flexivity is `Rigid` (frozen/escaped); see `full::ownership`.
///
/// The colorings form a **refinement tree** — each one refines (is more specific
/// than) its parent:
///
/// ```text
/// Unknown (absent — a non-regional or not-yet-resolved head; see `flexivity()`)
/// ├─ Irrelevant   (a value/shared record: carries no regional coloring)
/// └─ Regional     (unrefined: may still resolve to flex or rigid)
///    ├─ Flex      (region-local, mutable)
///    └─ Rigid     (frozen, materializable)
/// ```
///
/// Two colorings are **compatible** ([`compatible`](Self::compatible)) when one
/// refines to the other — i.e. they are comparable, a directed path connects
/// them in the tree. The only incompatibilities are the sibling pairs: `Flex`
/// versus `Rigid` (a mutable region-local value is not a frozen one), and
/// `Irrelevant` versus a regional coloring. This is a compatibility *check*, not
/// full lattice unification: it does not rewrite a `Regional` head to the more
/// refined `Flex`/`Rigid` it meets.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub enum Flexivity {
    Irrelevant,
    Regional,
    Flex,
    Rigid,
}

impl Flexivity {
    /// This coloring's parent in the refinement tree, or `None` for a child of
    /// the (absent) `Unknown` root.
    fn parent(self) -> Option<Flexivity> {
        match self {
            Flexivity::Irrelevant | Flexivity::Regional => None,
            Flexivity::Flex | Flexivity::Rigid => Some(Flexivity::Regional),
        }
    }

    /// Whether `self` is `other` or refines from it — `self` lies on the path
    /// from the root down to `other` (equivalently, `other` is an ancestor of
    /// `self`, or they are equal).
    fn refines_from(self, other: Flexivity) -> bool {
        self == other || self.parent().is_some_and(|p| p.refines_from(other))
    }

    /// Whether two colorings are compatible: one refines to the other, so a
    /// directed path connects them in the [refinement tree](Flexivity). `Flex`
    /// and `Rigid` (incomparable siblings), and `Irrelevant` versus a regional
    /// coloring, are the only incompatible pairs.
    pub fn compatible(self, other: Flexivity) -> bool {
        self.refines_from(other) || other.refines_from(self)
    }
}

/// A width-tagged integer type.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub enum IntTy {
    Signed(u16),
    Unsigned(u16),
}

/// An arbitrary-precision integer type. `core` declares both as enums
/// (`Nat { Zero, Succ(Nat) }`, `Int { OfNat(Nat), NegSucc(Nat) }`) for their
/// constructors and patterns, but the type itself is built in: values are
/// integers, never records.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug, Serialize, Deserialize)]
pub enum BigIntTy {
    /// `Nat`: the nonnegative integers.
    Nat,
    /// `Int`: all integers.
    Int,
}

impl BigIntTy {
    pub fn name(self) -> &'static str {
        match self {
            BigIntTy::Nat => "Nat",
            BigIntTy::Int => "Int",
        }
    }
}

/// Why `from as to` cannot convert when a built-in integer is involved, as a
/// clause the caller appends to its "cannot cast" diagnostic. A `Nat` holds no
/// negative value, so neither an `Int` nor a signed fixed-width integer casts
/// to it; floats do not convert to or from either built-in integer. Unsigned
/// integers and `char` cast to `Nat`, and every integer casts to `Int`.
///
/// The same rules hold within the `Arc` coloring, and a built-in integer never
/// converts to or from its own coloring: an atomically counted handle is never
/// re-colored.
pub fn bigint_cast_rejection(from: Ty<'_>, to: Ty<'_>) -> Option<&'static str> {
    match (from.bigint(), to.bigint()) {
        (Some((_, from_arc)), Some((_, to_arc))) if from_arc != to_arc => {
            Some("a built-in integer and its `Arc` coloring do not convert into each other")
        }
        (Some((BigIntTy::Int, _)), Some((BigIntTy::Nat, _))) => {
            Some("an `Int` may be negative; convert it to `Nat` explicitly")
        }
        (None, Some((BigIntTy::Nat, _)))
            if matches!(from.kind(), TyKind::Int(IntTy::Signed(_))) =>
        {
            Some(
                "a signed integer may be negative; cast it to `Int` and convert that to `Nat` explicitly",
            )
        }
        (Some(_), None) if matches!(to.kind(), TyKind::Fp(_)) => {
            Some("floats do not convert to or from built-in integers")
        }
        (None, Some(_)) if matches!(from.kind(), TyKind::Fp(_)) => {
            Some("floats do not convert to or from built-in integers")
        }
        _ => None,
    }
}

/// A floating-point type.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub enum FpTy {
    /// IEEE 754 binary float of the given width (16, 32, 64).
    Ieee(u16),
    BFloat16,
}

/// The synchronization discipline of a [`TyKind::Cell`], mirroring the
/// dialect's `CellKind` lattice (thread-safety design §4). The kind decides
/// whether the cell's box is atomically counted, whether the cell is `Sync`,
/// which element types it admits, and which `core::intrinsic::cell`
/// operations apply.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug, Serialize, Deserialize)]
pub enum CellKind {
    /// Surface `Cell<T>`: whole-element `get`/`set`, no synchronization.
    Plain,
    /// Surface `RefCell<T>`: adds the guarded `rmw` move-out region and the
    /// `in_use` flag observation.
    Exclusive,
    /// Surface `Atomic<T>`: an inline atomic arithmetic scalar; accesses are
    /// atomic loads/stores/rmw.
    Atomic,
    /// Surface `Mutex<T>`: accesses run inside a mutex critical section.
    Mutex,
    /// Surface `FlatLock<T>`: accesses run inside a flat-combining lock
    /// critical section (the body may execute on the combining thread).
    Flatlock,
    /// Surface `RwLock<T>`: reads (`get`/`rdlock`) share the read lock,
    /// writes (`set`/`rmw`) take it exclusively.
    Rwlock,
}

impl CellKind {
    /// The surface type-constructor name, also used by the textual IR.
    pub fn surface_name(self) -> &'static str {
        match self {
            CellKind::Plain => "Cell",
            CellKind::Exclusive => "RefCell",
            CellKind::Atomic => "Atomic",
            CellKind::Mutex => "Mutex",
            CellKind::Flatlock => "FlatLock",
            CellKind::Rwlock => "RwLock",
        }
    }

    /// Parse a surface / textual-IR type-constructor name.
    pub fn parse(name: &str) -> Option<CellKind> {
        match name {
            "Cell" => Some(CellKind::Plain),
            "RefCell" => Some(CellKind::Exclusive),
            "Atomic" => Some(CellKind::Atomic),
            "Mutex" => Some(CellKind::Mutex),
            "FlatLock" => Some(CellKind::Flatlock),
            "RwLock" => Some(CellKind::Rwlock),
            _ => None,
        }
    }

    /// Whether the cell is a synchronization primitive: born in an atomic
    /// shared box and `Sync` by itself (given its element bound).
    pub fn is_sync(self) -> bool {
        matches!(
            self,
            CellKind::Atomic | CellKind::Mutex | CellKind::Flatlock | CellKind::Rwlock
        )
    }

    /// Whether accesses are guarded by a lock. Lock-guarded cells require a
    /// `Sync` element: the lock only protects the stored slot, while clones
    /// of the element leave the critical section and are used concurrently.
    pub fn is_lock(self) -> bool {
        matches!(
            self,
            CellKind::Mutex | CellKind::Flatlock | CellKind::Rwlock
        )
    }
}

/// Whether memory may be written through an opaque pointer.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug, Serialize, Deserialize)]
pub enum PtrKind {
    /// Surface `Ptr<A>`.
    Mut,
    /// Surface `ConstPtr<A>`: a pointer to memory that is only read.
    Const,
}

impl PtrKind {
    /// The surface type-constructor name, also used by the textual IR.
    pub fn surface_name(self) -> &'static str {
        match self {
            PtrKind::Mut => "Ptr",
            PtrKind::Const => "ConstPtr",
        }
    }

    /// Parse a surface / textual-IR type-constructor name.
    pub fn parse(name: &str) -> Option<PtrKind> {
        match name {
            "Ptr" => Some(PtrKind::Mut),
            "ConstPtr" => Some(PtrKind::Const),
            _ => None,
        }
    }
}

/// The structure of a type. Compound variants hold interned children
/// (`Ty<'tcx>` and arena slices), so `TyKind` is `Copy` and its derived
/// `Eq`/`Hash` bottom out in pointer comparison — exactly the hash-cons key.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub enum TyKind<'tcx> {
    /// A user-defined nominal type applied to arguments, at a capability. `def`
    /// is the record's resolved [`DefId`], so the nominal identity is path-aware
    /// (distinct modules ⇒ distinct types) rather than by-name.
    Record {
        def: DefId,
        args: &'tcx [Ty<'tcx>],
        flex: Flexivity,
    },
    Int(IntTy),
    BigInt(BigIntTy),
    Fp(FpTy),
    Bool,
    Str,
    Char,
    Unit,
    /// An anonymous ordered product, stored inline. Empty products are Unit.
    Tuple(&'tcx [Ty<'tcx>]),
    Closure {
        params: &'tcx [Ty<'tcx>],
        ret: Ty<'tcx>,
    },
    /// A multidimensional array of `Plain` elements, reference counted as a
    /// whole; the extents are part of the type (`[f64; 512, 512]`). See
    /// issue #344. A dimension may be dynamic (`[f64; ?, 512]`), encoded as
    /// the [`DYNAMIC_EXTENT`] sentinel — the same `~0` convention as the
    /// dialect's `token<align, ?>` and MLIR's `ShapedType::kDynamic`; the
    /// runtime extent then travels as an operand of the constructing
    /// intrinsic, not in the type.
    Array {
        elem: Ty<'tcx>,
        dims: &'tcx [u64],
    },
    /// A transient value-semantics view of an array's data
    /// (`Tensor<f64>` or `Tensor<[f64; ?, 4]>`): the kernel-side tier that
    /// lowers to an MLIR ranked tensor type. Elements are numeric scalars or
    /// bool; extents are nonnegative signed-64-bit values or [`DYNAMIC_EXTENT`].
    /// Tensors admit zero extents and have no host allocation cap.
    /// Tensors are scope-confined: not storable in records, not capturable
    /// by closures, not FFI-crossing, and absent from plain `fn`
    /// signatures — materialization back to an array is the only way out.
    Tensor {
        elem: Ty<'tcx>,
        dims: &'tcx [u64],
    },
    /// A vector of lanes (`Simd<[f32; 4]>`, `Simd<[i8; 2, [16]]>`), lowered
    /// to the MLIR `vector` type. Elements are fixed-width integers, `f32`,
    /// `f64` or `bool`; a vector of `bool` is a mask. There is at least one
    /// extent and every extent is positive. With `scalable`, the last extent
    /// counts multiples of the target's `vscale`.
    Simd {
        elem: Ty<'tcx>,
        dims: &'tcx [u64],
        scalable: bool,
    },
    /// StableHLO async results: a nonempty, ordered list of ranked tensor types.
    /// This is a kernel SSA value, not an RC-managed host future. Payload type
    /// parameters remain symbolic until monomorphization.
    Future(&'tcx [Ty<'tcx>]),
    /// StableHLO side-effect ordering value. Tokens may fan out and join; the
    /// type does not impose an affine ownership discipline.
    Token,
    /// Builtin zero-field marker selecting logical device zero.
    DefaultPlacement,
    /// An immutable device-array handle, owned through one shared RC descriptor.
    /// `DevArray<f32>` has rank zero; `DevArray<[f32; ?, 0, 4], P>` preserves
    /// logical shape and the nominal compile-time placement marker `P`.
    /// Elements are PJRT numeric scalars. Placement type parameters remain
    /// symbolic until substitution, and are never erased into runtime values.
    DevArray {
        elem: Ty<'tcx>,
        dims: &'tcx [u64],
        /// A concrete marker or a type parameter; never runtime-erased.
        placement: Ty<'tcx>,
    },
    /// A shared mutable cell. The cell box is always reference-counted; `T`
    /// may itself contain reference-counted ownership. The [`CellKind`]
    /// mirrors the dialect's lattice and decides both the synchronization
    /// discipline and which `core::intrinsic::cell` operations apply.
    Cell {
        elem: Ty<'tcx>,
        kind: CellKind,
    },
    Nullable(Ty<'tcx>),
    /// The address space every target has (`core::ptr::Generic`):
    /// a zero-field marker, used as the `A` of a pointer type.
    GenericAddrSpace,
    /// An opaque pointer into the address space `space` (`Ptr<A>`,
    /// `ConstPtr<A>`). It carries no pointee type and no ownership: a null,
    /// dangling, or unaligned pointer is a valid value, and what it points
    /// to is named by each access. `space` is an `AddrSpace` marker or a
    /// type parameter bounded by it.
    Ptr {
        space: Ty<'tcx>,
        kind: PtrKind,
    },
    /// An immutable static sequence of constants (`ConstSeq<T>`): a view of
    /// compile-time constant data and its length, with no reference count.
    /// The element is a constant type (see [`crate::semi::const_eval`]); a
    /// generic element is checked again after substitution.
    ConstSeq(Ty<'tcx>),
    /// An atomically reference-counted coloring of a `[shared]` record:
    /// `Arc<X>` is the same nominal `X` behind a box whose refcount is
    /// adjusted with atomic operations, so the value may cross threads. Only
    /// the rc discipline differs — reads (projection, matching) see `X`.
    Arc(Ty<'tcx>),
    /// A rigid type parameter in scope.
    Generic(GenericId),
    /// An associated type of a trait whose implementing type is not known
    /// yet: `T::Name` for a type parameter `T` bounded by the trait. `args`
    /// are the trait reference's arguments, the implementing type first.
    /// Once that type is known, the type its impl binds replaces this one,
    /// so none remains after monomorphization.
    Assoc {
        trait_def: DefId,
        name: TokenKey,
        args: &'tcx [Ty<'tcx>],
    },
    /// A unification variable.
    Hole(HoleId),
    /// The error-recovery type; unifies with anything.
    Bottom,
}

/// An interned type: a pointer into the arena. `Copy`, with identity
/// equality/hashing.
#[derive(Clone, Copy)]
pub struct Ty<'tcx>(&'tcx TyKind<'tcx>);

impl<'tcx> Ty<'tcx> {
    /// The types this type is built from directly, in order.
    pub fn children(self) -> impl Iterator<Item = Ty<'tcx>> {
        let (list, rest): (&'tcx [Ty<'tcx>], [Option<Ty<'tcx>>; 2]) = match *self.kind() {
            TyKind::Record { args, .. }
            | TyKind::Assoc { args, .. }
            | TyKind::Tuple(args)
            | TyKind::Future(args) => (args, [None, None]),
            TyKind::Closure { params, ret } => (params, [Some(ret), None]),
            TyKind::DevArray {
                elem, placement, ..
            } => (&[], [Some(elem), Some(placement)]),
            TyKind::Array { elem, .. }
            | TyKind::Tensor { elem, .. }
            | TyKind::Simd { elem, .. }
            | TyKind::Cell { elem, .. }
            | TyKind::Ptr { space: elem, .. }
            | TyKind::Nullable(elem)
            | TyKind::ConstSeq(elem)
            | TyKind::Arc(elem) => (&[], [Some(elem), None]),
            TyKind::Int(_)
            | TyKind::BigInt(_)
            | TyKind::Fp(_)
            | TyKind::Bool
            | TyKind::Str
            | TyKind::Char
            | TyKind::Unit
            | TyKind::Token
            | TyKind::DefaultPlacement
            | TyKind::GenericAddrSpace
            | TyKind::Generic(_)
            | TyKind::Hole(_)
            | TyKind::Bottom => (&[], [None, None]),
        };
        list.iter().copied().chain(rest.into_iter().flatten())
    }

    /// This type with `f` applied to each of [`Self::children`].
    pub fn map_children(
        self,
        tcx: &TyCtxt<'tcx>,
        mut f: impl FnMut(Ty<'tcx>) -> Ty<'tcx>,
    ) -> Ty<'tcx> {
        let new: SmallVec<[Ty<'tcx>; 4]> = self.children().map(&mut f).collect();
        if new.iter().copied().eq(self.children()) {
            return self;
        }
        match *self.kind() {
            TyKind::Record { def, flex, .. } => tcx.mk_record(def, &new, flex),
            TyKind::Assoc {
                trait_def, name, ..
            } => tcx.mk_assoc(trait_def, name, &new),
            TyKind::Tuple(_) => tcx.mk_tuple(&new),
            TyKind::Future(_) => tcx.mk_future(&new),
            TyKind::Closure { .. } => {
                let (ret, params) = new.split_last().expect("a closure has a result");
                tcx.mk_closure(params, *ret)
            }
            TyKind::DevArray { dims, .. } => tcx.mk_devarray(new[0], dims, Some(new[1])),
            TyKind::Array { dims, .. } => tcx.mk_array(new[0], dims),
            TyKind::Tensor { dims, .. } => tcx.mk_tensor(new[0], dims),
            TyKind::Simd { dims, scalable, .. } => tcx.mk_simd(new[0], dims, scalable),
            TyKind::Cell { kind, .. } => tcx.mk_cell(new[0], kind),
            TyKind::Ptr { kind, .. } => tcx.mk_ptr(new[0], kind),
            TyKind::Nullable(_) => tcx.mk_nullable(new[0]),
            TyKind::ConstSeq(_) => tcx.mk_const_seq(new[0]),
            TyKind::Arc(_) => tcx.mk_arc(new[0]),
            TyKind::Int(_)
            | TyKind::BigInt(_)
            | TyKind::Fp(_)
            | TyKind::Bool
            | TyKind::Str
            | TyKind::Char
            | TyKind::Unit
            | TyKind::Token
            | TyKind::DefaultPlacement
            | TyKind::GenericAddrSpace
            | TyKind::Generic(_)
            | TyKind::Hole(_)
            | TyKind::Bottom => self,
        }
    }

    /// Call `f` on this type and on every type inside it, outermost first.
    pub fn walk(self, f: &mut impl FnMut(Ty<'tcx>)) {
        f(self);
        self.children().for_each(|child| child.walk(f));
    }

    /// Whether `pred` holds for this type or for a type inside it.
    pub fn any(self, pred: &mut impl FnMut(Ty<'tcx>) -> bool) -> bool {
        pred(self) || self.children().any(|child| child.any(pred))
    }

    /// Peel one `Arc` wrapper and return the inner type with its atomic flag.
    pub fn unwrap_arc(self) -> (Ty<'tcx>, bool) {
        match *self.kind() {
            TyKind::Arc(inner) => (inner, true),
            _ => (self, false),
        }
    }

    /// The built-in integer this type is, and whether its handle is counted
    /// atomically: `Nat`/`Int`, or their `Arc` coloring, which is the same
    /// integer behind an atomic reference count.
    pub fn bigint(self) -> Option<(BigIntTy, bool)> {
        let (inner, atomic) = self.unwrap_arc();
        match *inner.kind() {
            TyKind::BigInt(b) => Some((b, atomic)),
            _ => None,
        }
    }

    /// The element and extents of the host array this type is, and whether
    /// its box is counted atomically: `[T; e…]`, or its `Arc` coloring, which
    /// is the same array behind an atomic reference count.
    pub fn array(self) -> Option<(Ty<'tcx>, &'tcx [u64], bool)> {
        let (inner, atomic) = self.unwrap_arc();
        match *inner.kind() {
            TyKind::Array { elem, dims } => Some((elem, dims, atomic)),
            _ => None,
        }
    }

    /// The parameters and result of the closure this type is, and whether
    /// its box is counted atomically: `(A…) -> R`, or its `Arc` coloring.
    pub fn closure(self) -> Option<(&'tcx [Ty<'tcx>], Ty<'tcx>, bool)> {
        let (inner, atomic) = self.unwrap_arc();
        match *inner.kind() {
            TyKind::Closure { params, ret } => Some((params, ret, atomic)),
            _ => None,
        }
    }

    /// Whether a method mentioning this type in its signature can be lifted
    /// onto an `Arc<Nat>`/`Arc<Int>` receiver: the type is built only from
    /// machine scalars, `Unit`, built-in integers of either coloring, and
    /// tuples of these, so the atomic coloring maps it structurally.
    pub fn is_liftable(self) -> bool {
        match *self.kind() {
            TyKind::Int(_)
            | TyKind::Fp(_)
            | TyKind::Bool
            | TyKind::Char
            | TyKind::Unit
            | TyKind::BigInt(_) => true,
            TyKind::Arc(_) => self.bigint().is_some(),
            TyKind::Tuple(ps) => ps.iter().all(|p| p.is_liftable()),
            _ => false,
        }
    }

    /// Whether a built-in integer occurs anywhere in this type, plain
    /// (`atomic = false`) or `Arc`-colored (`atomic = true`).
    pub fn mentions_bigint(self, atomic: bool) -> bool {
        if let Some((_, a)) = self.bigint() {
            return a == atomic;
        }
        match *self.kind() {
            TyKind::Record { args, .. } => args.iter().any(|a| a.mentions_bigint(atomic)),
            TyKind::Closure { params, ret } => {
                params.iter().any(|p| p.mentions_bigint(atomic)) || ret.mentions_bigint(atomic)
            }
            TyKind::Nullable(inner) | TyKind::Arc(inner) | TyKind::ConstSeq(inner) => {
                inner.mentions_bigint(atomic)
            }
            TyKind::Cell { elem, .. }
            | TyKind::Array { elem, .. }
            | TyKind::Tensor { elem, .. } => elem.mentions_bigint(atomic),
            TyKind::Ptr { space, .. } => space.mentions_bigint(atomic),
            TyKind::DevArray { elem, .. } => elem.mentions_bigint(atomic),
            TyKind::Tuple(ps) | TyKind::Future(ps) => ps.iter().any(|p| p.mentions_bigint(atomic)),
            _ => false,
        }
    }

    /// Whether this is a machine scalar (integer, float, `bool`, `char`) —
    /// the types whose comparisons the backend lowers directly and whose
    /// comparison-trait impls the compiler registers itself.
    pub fn is_scalar(self) -> bool {
        matches!(
            self.kind(),
            TyKind::Int(_) | TyKind::Fp(_) | TyKind::Bool | TyKind::Char
        )
    }

    /// Whether what this type is gets decided later: a type parameter, an
    /// associated type, or an inference hole.
    pub fn is_open(self) -> bool {
        matches!(
            self.kind(),
            TyKind::Generic(_) | TyKind::Assoc { .. } | TyKind::Hole(_)
        )
    }

    /// The structure behind this handle.
    pub fn kind(self) -> &'tcx TyKind<'tcx> {
        self.0
    }

    /// The flexivity (regional coloring) a value of this type carries, if any.
    /// Only nominal records carry one today.
    pub fn flexivity(self) -> Option<Flexivity> {
        match self.0 {
            TyKind::Record { flex, .. } => Some(*flex),
            _ => None,
        }
    }
}

impl PartialEq for Ty<'_> {
    fn eq(&self, other: &Self) -> bool {
        ptr::eq(self.0, other.0)
    }
}

impl Eq for Ty<'_> {}

impl Hash for Ty<'_> {
    fn hash<H: Hasher>(&self, state: &mut H) {
        ptr::hash(self.0, state);
    }
}

impl fmt::Debug for Ty<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(self.0, f)
    }
}

/// The interning context: the arena plus the hash-cons table. Carry one of
/// these (by shared reference) wherever types are built.
pub struct TyCtxt<'tcx> {
    arena: &'tcx ArenaRef<'tcx>,
    intern: RefCell<FxHashMap<TyKind<'tcx>, Ty<'tcx>>>,
}

/// The largest number of fixed lanes a vector type may have.
pub const MAX_SIMD_LANES: u64 = 4096;

/// The extents of a vector type as written inside `Simd<[T; ...]>`: comma
/// separated, the last one in brackets when it is scalable.
pub fn simd_extents_text(dims: &[u64], scalable: bool) -> String {
    let last = dims.len().saturating_sub(1);
    dims.iter()
        .enumerate()
        .map(|(i, d)| match scalable && i == last {
            true => format!("[{d}]"),
            false => d.to_string(),
        })
        .collect::<Vec<_>>()
        .join(", ")
}

/// Whether a scalable vector occurs anywhere in `ty`.
pub fn mentions_scalable_simd(ty: Ty<'_>) -> bool {
    match *ty.kind() {
        TyKind::Simd { scalable, .. } => scalable,
        TyKind::Record { args, .. } | TyKind::Tuple(args) | TyKind::Future(args) => {
            args.iter().any(|&a| mentions_scalable_simd(a))
        }
        TyKind::Closure { params, ret } => {
            params.iter().any(|&p| mentions_scalable_simd(p)) || mentions_scalable_simd(ret)
        }
        TyKind::Array { elem, .. }
        | TyKind::Tensor { elem, .. }
        | TyKind::DevArray { elem, .. }
        | TyKind::Cell { elem, .. }
        | TyKind::Nullable(elem)
        | TyKind::ConstSeq(elem)
        | TyKind::Arc(elem) => mentions_scalable_simd(elem),
        _ => false,
    }
}

/// Whether an associated type occurs anywhere in `ty`.
pub fn mentions_assoc(ty: Ty<'_>) -> bool {
    ty.any(&mut |t| matches!(t.kind(), TyKind::Assoc { .. }))
}

/// Why `ty` is not a legal type because of a scalable vector in it, if it is
/// not. The size of a scalable vector is unknown when the program is
/// compiled, so it has no place in a layout: it is a value on its own, and
/// nothing may contain one. That includes a tuple, which is one value with
/// a layout.
pub fn scalable_storage_rejection(ty: Ty<'_>) -> Option<&'static str> {
    match *ty.kind() {
        TyKind::Simd { .. } => None,
        _ if mentions_scalable_simd(ty) => Some(
            "a scalable vector has no fixed size, so only a parameter, a result or a local may be one",
        ),
        _ => None,
    }
}

/// Why `ty` cannot be the element of a vector, if it cannot: lanes are
/// fixed-width integers up to 64 bits, `f32`, `f64` or `bool`.
pub fn simd_elem_rejection(ty: Ty<'_>) -> Option<&'static str> {
    match *ty.kind() {
        TyKind::Bool | TyKind::Bottom => None,
        TyKind::Int(IntTy::Signed(w) | IntTy::Unsigned(w)) if w <= 64 => None,
        TyKind::Fp(FpTy::Ieee(32 | 64)) => None,
        _ => Some("a lane is an integer of at most 64 bits, `f32`, `f64` or `bool`"),
    }
}

impl<'tcx> TyCtxt<'tcx> {
    pub fn new(arena: &'tcx ArenaRef<'tcx>) -> Self {
        TyCtxt {
            arena,
            intern: RefCell::new(FxHashMap::default()),
        }
    }

    /// Intern a kind, returning its canonical handle.
    pub fn mk(&self, kind: TyKind<'tcx>) -> Ty<'tcx> {
        if let Some(&ty) = self.intern.borrow().get(&kind) {
            return ty;
        }
        let allocated: &'tcx TyKind<'tcx> = self.arena.alloc(kind);
        let ty = Ty(allocated);
        self.intern.borrow_mut().insert(kind, ty);
        ty
    }

    /// Intern a slice of (already-interned) types into the arena.
    pub fn intern_tys(&self, tys: &[Ty<'tcx>]) -> &'tcx [Ty<'tcx>] {
        if tys.is_empty() {
            return &[];
        }
        self.arena.alloc_slice_copy(tys)
    }

    pub fn mk_int(&self, int: IntTy) -> Ty<'tcx> {
        self.mk(TyKind::Int(int))
    }

    pub fn mk_bigint(&self, ty: BigIntTy) -> Ty<'tcx> {
        self.mk(TyKind::BigInt(ty))
    }

    /// The atomic coloring of a liftable type (see [`Ty::is_liftable`]):
    /// every plain `Nat`/`Int` becomes `Arc<Nat>`/`Arc<Int>`.
    pub fn color_atomic(&self, ty: Ty<'tcx>) -> Ty<'tcx> {
        match *ty.kind() {
            TyKind::BigInt(_) => self.mk_arc(ty),
            TyKind::Tuple(ps) => {
                let ps: Vec<Ty<'tcx>> = ps.iter().map(|&p| self.color_atomic(p)).collect();
                self.mk_tuple(&ps)
            }
            _ => ty,
        }
    }

    pub fn mk_fp(&self, fp: FpTy) -> Ty<'tcx> {
        self.mk(TyKind::Fp(fp))
    }

    pub fn mk_bool(&self) -> Ty<'tcx> {
        self.mk(TyKind::Bool)
    }

    pub fn mk_str(&self) -> Ty<'tcx> {
        self.mk(TyKind::Str)
    }

    pub fn mk_char(&self) -> Ty<'tcx> {
        self.mk(TyKind::Char)
    }

    pub fn mk_unit(&self) -> Ty<'tcx> {
        self.mk(TyKind::Unit)
    }

    pub fn mk_generic(&self, generic: GenericId) -> Ty<'tcx> {
        self.mk(TyKind::Generic(generic))
    }

    pub fn mk_assoc(&self, trait_def: DefId, name: TokenKey, args: &[Ty<'tcx>]) -> Ty<'tcx> {
        let args = self.intern_tys(args);
        self.mk(TyKind::Assoc {
            trait_def,
            name,
            args,
        })
    }

    pub fn mk_hole(&self, hole: HoleId) -> Ty<'tcx> {
        self.mk(TyKind::Hole(hole))
    }

    pub fn mk_array(&self, elem: Ty<'tcx>, dims: &[u64]) -> Ty<'tcx> {
        let dims = self.alloc_slice(dims);
        self.mk(TyKind::Array { elem, dims })
    }

    pub fn mk_tensor(&self, elem: Ty<'tcx>, dims: &[u64]) -> Ty<'tcx> {
        // Tensor's single source argument can be a scalar or a shaped array.
        // Reapply that former after a generic argument has been substituted.
        if dims.is_empty()
            && let TyKind::Array { elem, dims } = elem.kind()
        {
            return self.mk_tensor(*elem, dims);
        }
        let dims = self.alloc_slice(dims);
        self.mk(TyKind::Tensor { elem, dims })
    }

    pub fn mk_tuple(&self, fields: &[Ty<'tcx>]) -> Ty<'tcx> {
        if fields.is_empty() {
            self.mk_unit()
        } else {
            self.mk(TyKind::Tuple(self.alloc_slice(fields)))
        }
    }

    pub fn mk_future(&self, payloads: &[Ty<'tcx>]) -> Ty<'tcx> {
        self.mk(TyKind::Future(self.alloc_slice(payloads)))
    }

    pub fn mk_devarray(
        &self,
        elem: Ty<'tcx>,
        dims: &[u64],
        placement: Option<Ty<'tcx>>,
    ) -> Ty<'tcx> {
        // A generic scalar/shape argument becomes its ranked representation
        // after substitution, just as DevArray<[f32; 2], P> does at the surface.
        let (elem, dims) = if dims.is_empty() {
            match *elem.kind() {
                TyKind::Array { elem, dims } => (elem, dims),
                _ => (elem, dims),
            }
        } else {
            (elem, dims)
        };
        self.mk(TyKind::DevArray {
            elem,
            dims: self.alloc_slice(dims),
            placement: placement.unwrap_or_else(|| self.mk(TyKind::DefaultPlacement)),
        })
    }

    pub fn mk_cell(&self, elem: Ty<'tcx>, kind: CellKind) -> Ty<'tcx> {
        self.mk(TyKind::Cell { elem, kind })
    }

    pub fn mk_nullable(&self, inner: Ty<'tcx>) -> Ty<'tcx> {
        self.mk(TyKind::Nullable(inner))
    }

    pub fn mk_simd(&self, elem: Ty<'tcx>, dims: &[u64], scalable: bool) -> Ty<'tcx> {
        let dims = self.alloc_slice(dims);
        self.mk(TyKind::Simd {
            elem,
            dims,
            scalable,
        })
    }

    pub fn mk_ptr(&self, space: Ty<'tcx>, kind: PtrKind) -> Ty<'tcx> {
        self.mk(TyKind::Ptr { space, kind })
    }

    pub fn mk_const_seq(&self, elem: Ty<'tcx>) -> Ty<'tcx> {
        self.mk(TyKind::ConstSeq(elem))
    }

    pub fn mk_arc(&self, inner: Ty<'tcx>) -> Ty<'tcx> {
        self.mk(TyKind::Arc(inner))
    }

    pub fn mk_record(&self, def: DefId, args: &[Ty<'tcx>], flex: Flexivity) -> Ty<'tcx> {
        let args = self.intern_tys(args);
        self.mk(TyKind::Record { def, args, flex })
    }

    pub fn mk_closure(&self, params: &[Ty<'tcx>], ret: Ty<'tcx>) -> Ty<'tcx> {
        let params = self.intern_tys(params);
        self.mk(TyKind::Closure { params, ret })
    }

    /// Allocate a value into the arena, returning a shared arena reference. Used
    /// by the Full MIR to keep its (arena-allocated, `Copy`) node tree alongside
    /// the types it references — these are *not* interned, just arena-owned.
    pub fn alloc<T>(&self, value: T) -> &'tcx T {
        self.arena.alloc(value)
    }

    /// Allocate a slice of `Copy` values into the arena.
    pub fn alloc_slice<T: Copy>(&self, slice: &[T]) -> &'tcx [T] {
        if slice.is_empty() {
            return &[];
        }
        self.arena.alloc_slice_copy(slice)
    }
}

#[cfg(test)]
mod tests {
    use super::Flexivity::{Flex, Irrelevant, Regional, Rigid};

    #[test]
    fn flexivity_compatibility_follows_the_refinement_tree() {
        // Reflexive, and symmetric.
        for x in [Irrelevant, Regional, Flex, Rigid] {
            assert!(x.compatible(x), "{x:?} should be compatible with itself");
            for y in [Irrelevant, Regional, Flex, Rigid] {
                assert_eq!(x.compatible(y), y.compatible(x), "symmetry {x:?}/{y:?}");
            }
        }
        // Regional is the parent of Flex and Rigid, so it refines to either.
        assert!(Regional.compatible(Flex));
        assert!(Regional.compatible(Rigid));
        // Siblings do not refine to each other.
        assert!(!Flex.compatible(Rigid));
        // Irrelevant is in a separate subtree from the regional colorings.
        assert!(!Irrelevant.compatible(Regional));
        assert!(!Irrelevant.compatible(Flex));
        assert!(!Irrelevant.compatible(Rigid));
    }
}
