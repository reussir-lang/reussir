//! Structural `Sync`: the single thread-safety auto trait.
//!
//! `Sync(τ)` holds when a value of type `τ` may be reached — aliased, read,
//! cloned, stored, dropped — from any thread concurrently. It subsumes both of
//! Rust's `Send` and `Sync` (duplicable rc handles collapse transfer into
//! sharing); the rules live in *agentic-note*: design-thread-safety-s2-2 and this
//! module is their implementation.
//!
//! The check is **structural** (an auto trait: derived, never written by the
//! user) and **coinductive**: re-encountering an `Arc` inner that is already
//! on the current checking path is success, so recursive arc'd structures
//! (`Arc<Node>` lists/trees) are well-formed — a genuine violation always
//! surfaces at a finite unfolding on some non-cyclic path.
//!
//! Two queries are exposed:
//!
//! - [`sync_verdict`]: is `τ` `Sync`? A bare `[shared]` record never is — its
//!   own box count is not atomic — no matter what its members are.
//! - [`wf_arc`]: is `Arc<X>` well-formed? The `Arc` makes the count of the
//!   box it wraps atomic, and a member that [lifts](lifts_below_arc) is
//!   checked in its `Arc` form. Each other member of `X` (the element of an
//!   array, an argument type of a closure) must be `Sync` as written. This
//!   runs *after* the kind gate
//!   ([`crate::semi::ty_eval::arc_inner_rejection`]) has admitted `X` as a
//!   shared rc box.
//!
//! A failed check carries a [`Witness`]: the member path to the offending
//! leaf and the reason, so diagnostics can say *which* member broke the type
//! instead of shrugging at the root.
//!
//! Record lookup is abstracted behind [`SyncEnv`] because the two callers
//! substitute differently: the elaborator instantiates member types with
//! [`crate::semi::infer::InferCtxt::instantiate_ty`], monomorphization with
//! [`crate::full::subst::subst_ty`]. An env may also answer "not known yet"
//! (unresolved def, fields not populated) — the verdict is then [`Blocked`]
//! and the caller defers to the monomorphization backstop, where every type
//! is ground and every record complete.
//!
//! [`Blocked`]: SyncVerdict::Blocked

use rustc_hash::FxHashMap;

use crate::semi::traits::SELECT_DEPTH_LIMIT;
use crate::semi::ty::{DefId, Ty, TyKind};

/// Record information the checker needs, provided by each phase.
pub trait SyncEnv<'tcx> {
    /// The record's declared capability; `None` when the def is unknown
    /// (error recovery) — the verdict blocks.
    fn default_cap(&self, def: DefId) -> Option<crate::semi::ctxt::DefaultCap>;

    /// The record's members instantiated at `args`, labeled for diagnostics
    /// (`name` / `.0` / `Variant.0`). `None` when the fields are not
    /// populated yet — the verdict blocks and the mono backstop re-checks.
    fn members(&self, def: DefId, args: &'tcx [Ty<'tcx>]) -> Option<Vec<(String, Ty<'tcx>)>>;

    /// Whether `def` is an opaque `#[ffi]` record: its box is the foreign
    /// non-atomic `Rc`, so it is never `Sync` and cannot re-color atomic.
    fn foreign(&self, _def: DefId) -> bool {
        false
    }

    /// The ground type of `ty`, a type parameter or an associated type, in
    /// the instance in check. `None` where no instance is in check: the
    /// verdict blocks.
    fn ground(&self, _ty: Ty<'tcx>) -> Option<Ty<'tcx>> {
        None
    }

    /// The name of the record `def`, for a diagnostic.
    fn record_name(&self, _def: DefId) -> Option<String> {
        None
    }
}

/// Whether a member of type `ty` lifts below an `Arc` box: it is read,
/// matched and constructed in its `Arc` form, `Arc<ty>`. A `[shared]` record
/// that is not `#[ffi]` lifts. `Nat`, `Int`, an array and a closure lift
/// also: the atomic box gives its kind to the handle or to the box of each.
/// No other kind does (*agentic-note*: design-thread-safety-s3-5).
pub fn lifts_below_arc<'tcx>(env: &dyn SyncEnv<'tcx>, ty: Ty<'tcx>) -> bool {
    use crate::semi::ctxt::DefaultCap;
    match *ty.kind() {
        TyKind::Record { def, .. } => {
            env.default_cap(def) == Some(DefaultCap::Shared) && !env.foreign(def)
        }
        TyKind::BigInt(_) | TyKind::Array { .. } | TyKind::Closure { .. } => true,
        // Scalars, `Arc`, cells, tuples, type parameters and kernel values.
        _ => false,
    }
}

/// Why a type is not `Sync`.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum NotSyncReason {
    /// A bare shared rc box (record, array, or closure): its refcount is not
    /// atomic, so two threads bumping it race.
    NonAtomicBox,
    /// A scope-confined kernel SSA value has no host thread-sharing ABI.
    KernelValue,
    /// A regional object; regions and threads do not mix (for now).
    Regional,
    /// A plain `Cell`: whole-element stores with no synchronization.
    PlainCell,
    /// A `RefCell`: the in-use guard flag is not atomic.
    ExclusiveCell,
    /// An opaque `#[ffi]` record: its box is the foreign non-atomic `Rc`,
    /// which no coloring can make atomic.
    ForeignBox,
    /// A `Nat` or `Int`: a heap integer's refcount is not atomic.
    BigInt,
    /// The member path has [`SELECT_DEPTH_LIMIT`] instances of one record,
    /// and the last is that many levels deeper than the first: the type
    /// grows at each level, so the check of it does not end.
    DepthLimit,
}

impl NotSyncReason {
    pub fn describe(self) -> &'static str {
        match self {
            NotSyncReason::KernelValue => "a scope-confined kernel SSA value",
            NotSyncReason::NonAtomicBox => "a plain `[shared]` rc box whose refcount is not atomic",
            NotSyncReason::Regional => "a regional object",
            NotSyncReason::PlainCell => "a plain `Cell`, which is unsynchronized",
            NotSyncReason::ExclusiveCell => "a `RefCell`, whose in-use guard is not atomic",
            NotSyncReason::ForeignBox => {
                "an opaque `#[ffi]` record, whose foreign box is never atomic"
            }
            NotSyncReason::BigInt => "an arbitrary-precision integer, whose refcount is not atomic",
            NotSyncReason::DepthLimit => {
                "nested in more instances of one record than the `Sync` check follows"
            }
        }
    }
}

/// A member that generic code reads at a type parameter or an associated
/// type, and the type that an instance gives it.
#[derive(Clone, Copy, Debug)]
pub struct ParamMember<'tcx> {
    /// The member type as the generic code writes it.
    pub written: Ty<'tcx>,
    /// The ground type in the instance.
    pub ground: Ty<'tcx>,
    /// The length of the member path to this member.
    pub depth: usize,
}

/// The member path to a `!Sync` leaf, for diagnostics.
#[derive(Clone, Debug)]
pub struct Witness<'tcx> {
    /// Member labels from the checked root down to the leaf, e.g.
    /// `["next", "Cons.1"]`. Empty when the root itself is the leaf.
    pub path: Vec<String>,
    /// The offending type.
    pub leaf: Ty<'tcx>,
    pub reason: NotSyncReason,
    /// The member of generic code that has the leaf, if one has it.
    pub param: Option<ParamMember<'tcx>>,
    /// The name of the record at the limit of a [`NotSyncReason::DepthLimit`].
    pub record: Option<String>,
}

/// The number of member labels that the report of a [`NotSyncReason::DepthLimit`]
/// shows: the labels repeat after the first levels.
const SHOWN_GROWTH_LEVELS: usize = 6;

impl<'tcx> Witness<'tcx> {
    /// Render as a diagnostic fragment: `` member `a.b` is <reason> `` (or
    /// `it is <reason>` for the root).
    pub fn describe(&self) -> String {
        let reason = self.reason_text();
        match (self.path.as_slice(), self.reason) {
            ([], _) => format!("it is {reason}"),
            (path, NotSyncReason::DepthLimit) if path.len() > SHOWN_GROWTH_LEVELS => format!(
                "member `{}.…` is {reason}",
                path[..SHOWN_GROWTH_LEVELS].join(".")
            ),
            (path, _) => format!("member `{}` is {reason}", path.join(".")),
        }
    }

    /// The reason as a diagnostic fragment.
    pub fn reason_text(&self) -> String {
        match (self.reason, &self.record) {
            (NotSyncReason::DepthLimit, Some(record)) => format!(
                "nested in more than {SELECT_DEPTH_LIMIT} instances of the record `{record}`, \
                 and the `Sync` check stops at that number"
            ),
            (reason, _) => reason.describe().to_owned(),
        }
    }

    /// The repair of the leaf, if one exists. `show` renders a type.
    pub fn repair(&self, show: impl Fn(Ty<'tcx>) -> String) -> Option<String> {
        match (self.reason, self.leaf.kind()) {
            (
                NotSyncReason::NonAtomicBox,
                TyKind::Record { .. }
                | TyKind::Array { .. }
                | TyKind::DevArray { .. }
                | TyKind::Closure { .. },
            )
            | (NotSyncReason::BigInt, _) => {
                let leaf = show(self.leaf);
                Some(format!(
                    "`{leaf}` does not lift to its `Arc` form at this position; write the \
                     type `Arc<{leaf}>` there"
                ))
            }
            (
                NotSyncReason::PlainCell | NotSyncReason::ExclusiveCell,
                TyKind::Cell { elem, .. },
            ) => {
                let elem = show(*elem);
                Some(format!(
                    "a cell does not lift, because an `Arc` gives it no lock; use \
                     `Mutex<{elem}>`, `RwLock<{elem}>` or `FlatLock<{elem}>`"
                ))
            }
            (NotSyncReason::ForeignBox, _) => Some(
                "an `#[ffi]` record has no `Arc` form: the foreign code owns its count".to_owned(),
            ),
            (
                NotSyncReason::NonAtomicBox
                | NotSyncReason::PlainCell
                | NotSyncReason::ExclusiveCell
                | NotSyncReason::KernelValue
                | NotSyncReason::Regional
                | NotSyncReason::DepthLimit,
                _,
            ) => None,
        }
    }
}

#[derive(Clone, Debug)]
pub enum SyncVerdict<'tcx> {
    Sync,
    NotSync(Witness<'tcx>),
    /// The answer depends on a generic, a hole, or a not-yet-known record —
    /// defer; monomorphization re-checks every ground instantiation.
    Blocked,
}

/// Is `τ` `Sync`?
pub fn sync_verdict<'tcx>(env: &dyn SyncEnv<'tcx>, ty: Ty<'tcx>) -> SyncVerdict<'tcx> {
    Cx::new(env).check(ty)
}

/// Is `Arc<inner>` well-formed? Run after the kind gate has admitted `inner`
/// as a shared rc box; inners the gate rejects report there and yield `Sync`
/// here to avoid double diagnostics.
pub fn wf_arc<'tcx>(env: &dyn SyncEnv<'tcx>, inner: Ty<'tcx>) -> SyncVerdict<'tcx> {
    Cx::new(env).arc(inner)
}

/// A verdict that [`Cx`] keeps for a type: it has no witness.
#[derive(Clone, Copy)]
enum Kept {
    Sync,
    Blocked,
}

struct Cx<'e, 'tcx> {
    env: &'e dyn SyncEnv<'tcx>,
    /// Arc inners currently being wf-checked on this path, each with its
    /// position on the path: a re-encounter is a cycle and coinductively
    /// succeeds.
    on_path: FxHashMap<Ty<'tcx>, usize>,
    path: Vec<String>,
    /// For each record in check on this path: the number of its instances,
    /// and the nesting depth of the first.
    open: FxHashMap<DefId, (usize, usize)>,
    /// The nesting depth of each type that the limit measured.
    depths: FxHashMap<Ty<'tcx>, usize>,
    /// The lowest position on the path of an inner that the cycle rule met
    /// again during the check in work.
    cycle_floor: usize,
    /// The verdict of each type whose check met again no inner that was on
    /// the path before it, with the `lift` of the check. Such a verdict
    /// holds on each path. A type that has one member type at many
    /// positions is thus checked one time.
    kept: FxHashMap<(bool, Ty<'tcx>), Kept>,
    /// Whether the type in check is a member of a `[shared]` record or an
    /// element of an array below an `Arc`, also through `Nullable`. Such a
    /// member is checked in its `Arc` form if it [lifts](lifts_below_arc).
    /// The member of a `[value]` record or a tuple, a closure argument and
    /// a cell element are checked as written: nothing gives them the `Arc`
    /// form when the program reads them.
    lift: bool,
    /// The member of generic code whose ground type is in check.
    param: Option<ParamMember<'tcx>>,
}

impl<'e, 'tcx> Cx<'e, 'tcx> {
    fn new(env: &'e dyn SyncEnv<'tcx>) -> Self {
        Cx {
            env,
            on_path: FxHashMap::default(),
            path: Vec::new(),
            open: FxHashMap::default(),
            depths: FxHashMap::default(),
            cycle_floor: usize::MAX,
            kept: FxHashMap::default(),
            lift: false,
            param: None,
        }
    }

    fn refute(&self, leaf: Ty<'tcx>, reason: NotSyncReason) -> SyncVerdict<'tcx> {
        SyncVerdict::NotSync(Witness {
            path: self.path.clone(),
            leaf,
            reason,
            param: self.param,
            record: None,
        })
    }

    /// The ground type of a type parameter or an associated type, where an
    /// instance is in check.
    fn ground(&self, ty: Ty<'tcx>) -> Option<Ty<'tcx>> {
        self.env.ground(ty).filter(|&ground| ground != ty)
    }

    /// Generic code reads a member of type `written` as written: no part of
    /// the member lifts there. Thus its ground type is checked as written
    /// (*agentic-note*: design-thread-safety-s3-5).
    fn param_member(&mut self, written: Ty<'tcx>) -> SyncVerdict<'tcx> {
        let Some(ground) = self.ground(written) else {
            return SyncVerdict::Blocked;
        };
        let lift = std::mem::replace(&mut self.lift, false);
        let param = self.param.replace(ParamMember {
            written,
            ground,
            depth: self.path.len(),
        });
        let verdict = self.check(ground);
        self.param = param;
        self.lift = lift;
        verdict
    }

    /// Check one labeled part of the type in check. `lift` tells whether the
    /// part is a member that can take its `Arc` form.
    fn part(&mut self, lift: bool, label: String, ty: Ty<'tcx>) -> SyncVerdict<'tcx> {
        let saved = std::mem::replace(&mut self.lift, lift);
        self.path.push(label);
        let verdict = self.check(ty);
        self.path.pop();
        self.lift = saved;
        verdict
    }

    /// Fold a labeled member list: the first definite failure wins; a block
    /// only surfaces when nothing fails outright.
    fn fold(
        &mut self,
        lift: bool,
        members: impl IntoIterator<Item = (String, Ty<'tcx>)>,
    ) -> SyncVerdict<'tcx> {
        let mut blocked = false;
        for (label, ty) in members {
            match self.part(lift, label, ty) {
                SyncVerdict::Sync => {}
                SyncVerdict::Blocked => blocked = true,
                refuted @ SyncVerdict::NotSync(_) => return refuted,
            }
        }
        if blocked {
            SyncVerdict::Blocked
        } else {
            SyncVerdict::Sync
        }
    }

    /// The nesting depth of `ty`: one more than that of its deepest child.
    fn depth(&mut self, ty: Ty<'tcx>) -> usize {
        if let Some(&depth) = self.depths.get(&ty) {
            return depth;
        }
        let children = ty.children().map(|child| self.depth(child)).max();
        let depth = 1 + children.unwrap_or(0);
        self.depths.insert(ty, depth);
        depth
    }

    /// Fold the members of `ty`, an instance of the record `def`.
    ///
    /// The cycle rule ends the check of a recursive type. It does not end
    /// the check of a record that has a larger instance of itself as a
    /// member: each level is a new type. That check ends at the limit: the
    /// path has [`SELECT_DEPTH_LIMIT`] instances of the record, and `ty` is
    /// that many levels deeper than the first. A long chain of different
    /// records and a deep type that does not grow stay below the limit.
    fn record(
        &mut self,
        lift: bool,
        ty: Ty<'tcx>,
        def: DefId,
        args: &'tcx [Ty<'tcx>],
    ) -> SyncVerdict<'tcx> {
        let depth = self.depth(ty);
        let (open, first) = self.open.get(&def).copied().unwrap_or((0, depth));
        if open >= SELECT_DEPTH_LIMIT && depth >= first + SELECT_DEPTH_LIMIT {
            return SyncVerdict::NotSync(Witness {
                path: self.path.clone(),
                leaf: ty,
                reason: NotSyncReason::DepthLimit,
                param: self.param,
                record: self.env.record_name(def),
            });
        }
        let Some(members) = self.env.members(def, args) else {
            return SyncVerdict::Blocked;
        };
        self.open.insert(def, (open + 1, first));
        let verdict = self.fold(lift, members);
        self.open.insert(def, (open, first));
        verdict
    }

    /// `Sync(Arc<inner>)`, which is the well-formedness of `Arc<inner>`.
    /// Coinduction: an inner already in check on this path is a cycle and
    /// holds; a real violation shows at a finite unfolding elsewhere.
    fn arc(&mut self, inner: Ty<'tcx>) -> SyncVerdict<'tcx> {
        if let Some(&at) = self.on_path.get(&inner) {
            self.cycle_floor = self.cycle_floor.min(at);
            return SyncVerdict::Sync;
        }
        self.on_path.insert(inner, self.on_path.len());
        let verdict = self.wf(inner);
        self.on_path.remove(&inner);
        verdict
    }

    fn check(&mut self, ty: Ty<'tcx>) -> SyncVerdict<'tcx> {
        let key = (self.lift, ty);
        match self.kept.get(&key) {
            Some(Kept::Sync) => return SyncVerdict::Sync,
            Some(Kept::Blocked) => return SyncVerdict::Blocked,
            None => {}
        }
        let below = self.on_path.len();
        let outer = std::mem::replace(&mut self.cycle_floor, usize::MAX);
        let verdict = self.check_impl(ty);
        // Each cycle of this check is below `ty`.
        let closed = self.cycle_floor >= below;
        self.cycle_floor = self.cycle_floor.min(outer);
        match verdict {
            SyncVerdict::Sync if closed => self.kept.insert(key, Kept::Sync),
            SyncVerdict::Blocked if closed => self.kept.insert(key, Kept::Blocked),
            // A cycle through a type above `ty`, or a witness with its path.
            SyncVerdict::Sync | SyncVerdict::Blocked | SyncVerdict::NotSync(_) => None,
        };
        verdict
    }

    fn check_impl(&mut self, ty: Ty<'tcx>) -> SyncVerdict<'tcx> {
        use crate::semi::ctxt::DefaultCap;
        if self.lift && lifts_below_arc(self.env, ty) {
            return self.arc(ty);
        }
        match *ty.kind() {
            TyKind::Int(_)
            | TyKind::Fp(_)
            | TyKind::Bool
            | TyKind::Char
            | TyKind::Unit
            // `str` values are immutable byte references; the frontend type
            // does not carry a lifescope (yet), so global and local strs are
            // not distinguished here — see the str caveat in *agentic-note*: design-thread-safety.
            | TyKind::Str
            // Immutable static data with scalar elements.
            | TyKind::ConstSeq(_)
            // Error recovery: don't cascade.
            | TyKind::Bottom => SyncVerdict::Sync,
            TyKind::DefaultPlacement => SyncVerdict::Sync,
            // An address is plain data; every access through it is the
            // caller's to justify.
            TyKind::Ptr { .. } | TyKind::GenericAddrSpace | TyKind::Simd { .. } => {
                SyncVerdict::Sync
            }
            TyKind::Tuple(fields) => self.fold(
                false,
                fields
                    .iter()
                    .enumerate()
                    .map(|(i, &ty)| (format!("tuple field {i}"), ty)),
            ),
            TyKind::Generic(_) | TyKind::Assoc { .. } => self.param_member(ty),
            TyKind::Hole(_) => SyncVerdict::Blocked,
            // A member below `Nullable` keeps its member position.
            TyKind::Nullable(inner) => self.check(inner),
            // The cell verdict follows the kind lattice (thread-safety
            // design §4): a plain/exclusive cell is unsynchronized and
            // refutes; an atomic cell is `Sync` outright (its element is an
            // arithmetic scalar by formation); a lock-guarded cell is `Sync`
            // exactly when its element is — the lock protects the stored
            // slot, but clones of the element leave the critical section and
            // are used concurrently, so the element must carry its own
            // thread safety.
            TyKind::Cell { elem, kind } => {
                use crate::semi::ty::CellKind;
                match kind {
                    CellKind::Plain => self.refute(ty, NotSyncReason::PlainCell),
                    CellKind::Exclusive => self.refute(ty, NotSyncReason::ExclusiveCell),
                    CellKind::Atomic => SyncVerdict::Sync,
                    CellKind::Mutex | CellKind::Flatlock | CellKind::Rwlock => self.part(
                        false,
                        format!("the `{}` element", kind.surface_name()),
                        elem,
                    ),
                }
            }
            // Bare shared rc boxes: never `Sync`, regardless of contents —
            // shareability is carried by the box coloring (`Arc`), not the
            // nominal type. A tensor refutes for the same reason its backing
            // array does: it is a scope-confined view of that box's data.
            TyKind::Future(_) | TyKind::Token => self.refute(ty, NotSyncReason::KernelValue),
            TyKind::BigInt(_) => self.refute(ty, NotSyncReason::BigInt),
            TyKind::Array { .. }
            | TyKind::DevArray { .. }
            | TyKind::Tensor { .. }
            | TyKind::Closure { .. } => self.refute(ty, NotSyncReason::NonAtomicBox),
            TyKind::Record { def, args, .. } => match self.env.default_cap(def) {
                None => SyncVerdict::Blocked,
                Some(DefaultCap::Shared) if self.env.foreign(def) => {
                    self.refute(ty, NotSyncReason::ForeignBox)
                }
                Some(DefaultCap::Shared) => self.refute(ty, NotSyncReason::NonAtomicBox),
                Some(DefaultCap::Regional) => self.refute(ty, NotSyncReason::Regional),
                // A `[value]` record is inline storage: `Sync` iff its
                // members are.
                Some(DefaultCap::Value) => self.record(false, ty, def, args),
            },
            TyKind::Arc(inner) => self.arc(inner),
        }
    }

    /// The `Arc` member rule. Anything the kind gate rejects as an arc inner
    /// (scalars, cells, value/regional records, nested arcs, nullables) is
    /// reported by the gate at its own site; here those yield `Sync` so one
    /// error is emitted, not two.
    fn wf(&mut self, inner: Ty<'tcx>) -> SyncVerdict<'tcx> {
        use crate::semi::ctxt::DefaultCap;
        match *inner.kind() {
            // An arc'd built-in integer has no members: the atomic count is
            // its whole thread-safety story.
            TyKind::BigInt(_) => SyncVerdict::Sync,
            TyKind::Record { def, args, .. } => match self.env.default_cap(def) {
                // The kind gate admits an opaque `#[ffi]` record as a shared
                // box, but its box is the foreign `Rc` — the atomic coloring
                // cannot reach it.
                Some(DefaultCap::Shared) if self.env.foreign(def) => {
                    self.refute(inner, NotSyncReason::ForeignBox)
                }
                Some(DefaultCap::Shared) => self.record(true, inner, def, args),
                None => SyncVerdict::Blocked,
                // Value/regional inners: the kind gate's error.
                Some(_) => SyncVerdict::Sync,
            },
            TyKind::DevArray { .. } => SyncVerdict::Sync,
            // An element of an `Arc` array is a member of the atomic box.
            TyKind::Array { elem, .. } => self.part(true, "the array element".to_owned(), elem),
            // Argument types only: applied arguments become captures, so the
            // type-level bound covers every later partial application. The
            // creation-site check of *environment* captures lands with arc'd
            // closure construction.
            TyKind::Closure { params, .. } => self.fold(
                false,
                params
                    .iter()
                    .enumerate()
                    .map(|(i, &p)| (format!("closure argument {i}"), p)),
            ),
            // Generic code does not read below an `Arc` of a type parameter:
            // the ground inner has the ground rule.
            TyKind::Generic(_) | TyKind::Assoc { .. } => match self.ground(inner) {
                Some(ground) => self.wf(ground),
                None => SyncVerdict::Blocked,
            },
            TyKind::Hole(_) | TyKind::Bottom => SyncVerdict::Blocked,
            // Everything else is the kind gate's error.
            _ => SyncVerdict::Sync,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::semi::ctxt::DefaultCap;
    use crate::semi::ty::{BigIntTy, CellKind, Flexivity, IntTy, Ty, TyCtxt};
    use crate::with_tcx;
    use rustc_hash::FxHashSet;

    /// One synthetic record: its capability, and its members (`None` for an
    /// opaque record) pre-instantiated — the tests use no generics.
    type TestRecord<'tcx> = (DefaultCap, Option<Vec<(String, Ty<'tcx>)>>);

    /// A synthetic record table: `def ↦ (cap, members)`, and the `#[ffi]`
    /// records.
    #[derive(Default)]
    struct TestEnv<'tcx> {
        records: FxHashMap<DefId, TestRecord<'tcx>>,
        foreign: FxHashSet<DefId>,
    }

    impl<'tcx> SyncEnv<'tcx> for TestEnv<'tcx> {
        fn default_cap(&self, def: DefId) -> Option<DefaultCap> {
            self.records.get(&def).map(|(cap, _)| *cap)
        }
        fn members(&self, def: DefId, _args: &'tcx [Ty<'tcx>]) -> Option<Vec<(String, Ty<'tcx>)>> {
            self.records.get(&def).and_then(|(_, m)| m.clone())
        }
        fn foreign(&self, def: DefId) -> bool {
            self.foreign.contains(&def)
        }
    }

    fn rec<'tcx>(tcx: &TyCtxt<'tcx>, def: u32) -> Ty<'tcx> {
        tcx.mk_record(DefId(def), &[], Flexivity::Irrelevant)
    }

    #[test]
    fn scalars_are_sync() {
        with_tcx(|tcx: &TyCtxt| {
            let env = TestEnv::default();
            for ty in [tcx.mk_int(IntTy::Unsigned(64)), tcx.mk_bool(), tcx.mk_str()] {
                assert!(matches!(sync_verdict(&env, ty), SyncVerdict::Sync));
            }
        });
    }

    #[test]
    fn device_handles_require_atomic_coloring_for_sync() {
        with_tcx(|tcx: &TyCtxt| {
            let env = TestEnv::default();
            let device = tcx.mk_devarray(tcx.mk_int(IntTy::Unsigned(32)), &[0, 4], None);
            assert!(matches!(
                sync_verdict(&env, device),
                SyncVerdict::NotSync(_)
            ));
            assert!(matches!(wf_arc(&env, device), SyncVerdict::Sync));
            assert!(matches!(
                sync_verdict(&env, tcx.mk_arc(device)),
                SyncVerdict::Sync
            ));
            assert!(matches!(
                sync_verdict(&env, tcx.mk(TyKind::DefaultPlacement)),
                SyncVerdict::Sync
            ));
        });
    }

    #[test]
    fn bare_shared_record_is_never_sync() {
        with_tcx(|tcx: &TyCtxt| {
            let mut env = TestEnv::default();
            // Even with all-Sync members: shareability is the box coloring's.
            env.records.insert(
                DefId(0),
                (
                    DefaultCap::Shared,
                    Some(vec![("a".into(), tcx.mk_int(IntTy::Signed(32)))]),
                ),
            );
            let verdict = sync_verdict(&env, rec(tcx, 0));
            let SyncVerdict::NotSync(w) = verdict else {
                panic!("expected NotSync, got {verdict:?}");
            };
            assert_eq!(w.reason, NotSyncReason::NonAtomicBox);
            assert!(w.path.is_empty());
        });
    }

    #[test]
    fn value_record_folds_members_with_path() {
        with_tcx(|tcx: &TyCtxt| {
            let mut env = TestEnv::default();
            // [value] Mid { leaf: Leaf }, [shared] Leaf {} — the witness
            // names the nested member path.
            env.records
                .insert(DefId(1), (DefaultCap::Shared, Some(vec![])));
            let leaf = rec(tcx, 1);
            env.records.insert(
                DefId(2),
                (DefaultCap::Value, Some(vec![("leaf".into(), leaf)])),
            );
            let mid = rec(tcx, 2);
            env.records
                .insert(DefId(3), (DefaultCap::Value, Some(vec![("m".into(), mid)])));
            let SyncVerdict::NotSync(w) = sync_verdict(&env, rec(tcx, 3)) else {
                panic!("expected NotSync");
            };
            assert_eq!(w.path, vec!["m".to_owned(), "leaf".to_owned()]);
            assert_eq!(w.reason, NotSyncReason::NonAtomicBox);
        });
    }

    #[test]
    fn arc_wf_requires_sync_members() {
        with_tcx(|tcx: &TyCtxt| {
            let mut env = TestEnv::default();
            // [shared] Pair { a: i32 } — Arc<Pair> is WF and Sync.
            env.records.insert(
                DefId(0),
                (
                    DefaultCap::Shared,
                    Some(vec![("a".into(), tcx.mk_int(IntTy::Signed(32)))]),
                ),
            );
            let pair = rec(tcx, 0);
            assert!(matches!(wf_arc(&env, pair), SyncVerdict::Sync));
            assert!(matches!(
                sync_verdict(&env, tcx.mk_arc(pair)),
                SyncVerdict::Sync
            ));

            // [shared] Holder { p: Pair, q: Nullable<Pair> }: each member is
            // checked in its `Arc` form, and `Arc<Pair>` is well-formed.
            env.records.insert(
                DefId(1),
                (
                    DefaultCap::Shared,
                    Some(vec![
                        ("p".into(), pair),
                        ("q".into(), tcx.mk_nullable(pair)),
                    ]),
                ),
            );
            let holder = rec(tcx, 1);
            assert!(matches!(wf_arc(&env, holder), SyncVerdict::Sync));
            // The bare record is not `Sync` where no `Arc` is above it.
            assert!(matches!(
                sync_verdict(&env, holder),
                SyncVerdict::NotSync(_)
            ));
        });
    }

    #[test]
    fn lifted_member_is_checked_in_its_arc_form() {
        with_tcx(|tcx: &TyCtxt| {
            let mut env = TestEnv::default();
            let i32t = tcx.mk_int(IntTy::Signed(32));
            // [shared] Leaf { c: Cell<i32> }, [shared] Mid { leaf: Leaf },
            // [shared] Top { m: Mid }: the witness path goes through each
            // lifted member to the cell.
            env.records.insert(
                DefId(0),
                (
                    DefaultCap::Shared,
                    Some(vec![("c".into(), tcx.mk_cell(i32t, CellKind::Plain))]),
                ),
            );
            env.records.insert(
                DefId(1),
                (DefaultCap::Shared, Some(vec![("leaf".into(), rec(tcx, 0))])),
            );
            env.records.insert(
                DefId(2),
                (DefaultCap::Shared, Some(vec![("m".into(), rec(tcx, 1))])),
            );
            let SyncVerdict::NotSync(w) = wf_arc(&env, rec(tcx, 2)) else {
                panic!("expected NotSync");
            };
            assert_eq!(
                w.path,
                vec!["m".to_owned(), "leaf".to_owned(), "c".to_owned()]
            );
            assert_eq!(w.reason, NotSyncReason::PlainCell);
        });
    }

    #[test]
    fn members_that_do_not_lift_are_checked_as_written() {
        with_tcx(|tcx: &TyCtxt| {
            let mut env = TestEnv::default();
            env.records
                .insert(DefId(0), (DefaultCap::Shared, Some(vec![])));
            let leaf = rec(tcx, 0);
            env.records.insert(
                DefId(1),
                (DefaultCap::Value, Some(vec![("leaf".into(), leaf)])),
            );
            env.records
                .insert(DefId(2), (DefaultCap::Shared, Some(vec![])));
            env.foreign.insert(DefId(2));
            let i32t = tcx.mk_int(IntTy::Signed(32));
            // Each row: a member of a `[shared]` record below an `Arc`, and
            // the path to the plain box that it holds.
            let rows = [
                (rec(tcx, 1), vec!["m", "leaf"]),
                (tcx.mk_tuple(&[i32t, leaf]), vec!["m", "tuple field 1"]),
                // The element of an array lifts, and a part of it does not.
                (
                    tcx.mk_array(rec(tcx, 1), &[4]),
                    vec!["m", "the array element", "leaf"],
                ),
                (
                    tcx.mk_arc(tcx.mk_array(tcx.mk_tuple(&[i32t, leaf]), &[4])),
                    vec!["m", "the array element", "tuple field 1"],
                ),
                (
                    tcx.mk_closure(&[leaf], i32t),
                    vec!["m", "closure argument 0"],
                ),
                (
                    tcx.mk_cell(leaf, CellKind::Mutex),
                    vec!["m", "the `Mutex` element"],
                ),
            ];
            let foreign = [
                (rec(tcx, 2), vec!["m"]),
                (tcx.mk_nullable(rec(tcx, 2)), vec!["m"]),
                (
                    tcx.mk_array(rec(tcx, 2), &[4]),
                    vec!["m", "the array element"],
                ),
            ];
            let rows = rows
                .into_iter()
                .map(|(member, path)| (member, path, NotSyncReason::NonAtomicBox))
                .chain(foreign.map(|(member, path)| (member, path, NotSyncReason::ForeignBox)));
            for (member, path, reason) in rows {
                env.records.insert(
                    DefId(3),
                    (DefaultCap::Shared, Some(vec![("m".into(), member)])),
                );
                let verdict = wf_arc(&env, rec(tcx, 3));
                let SyncVerdict::NotSync(w) = verdict else {
                    panic!("expected NotSync for {member:?}, got {verdict:?}");
                };
                assert_eq!(w.path, path, "{member:?}");
                assert_eq!(w.reason, reason, "{member:?}");
            }
        });
    }

    /// `Nest<T> { Flat(T), Deep(Nest<G<T>>) }`: each level of `Deep.0` is a
    /// new instance, so the members follow the argument. `G<T>` is
    /// `(T, T)`, or `Cell<T>` if `cell` is set. `Root { g: Nest<i64> }` is
    /// `DefId(1)`, and `Node { next: Nullable<Node> }` is `DefId(2)`.
    struct GrowEnv<'a, 'tcx> {
        tcx: &'a TyCtxt<'tcx>,
        cell: bool,
    }

    impl<'tcx> GrowEnv<'_, 'tcx> {
        fn nest(&self, arg: Ty<'tcx>) -> Ty<'tcx> {
            self.tcx.mk_record(DefId(0), &[arg], Flexivity::Irrelevant)
        }
    }

    impl<'tcx> SyncEnv<'tcx> for GrowEnv<'_, 'tcx> {
        fn default_cap(&self, _def: DefId) -> Option<DefaultCap> {
            Some(DefaultCap::Shared)
        }
        fn members(&self, def: DefId, args: &'tcx [Ty<'tcx>]) -> Option<Vec<(String, Ty<'tcx>)>> {
            let i64t = self.tcx.mk_int(IntTy::Signed(64));
            if def == DefId(1) {
                return Some(vec![("g".to_owned(), self.nest(i64t))]);
            }
            if def == DefId(2) {
                let node = self.tcx.mk_record(def, &[], Flexivity::Irrelevant);
                return Some(vec![("next".to_owned(), self.tcx.mk_nullable(node))]);
            }
            let grown = if self.cell {
                self.tcx.mk_cell(args[0], CellKind::Plain)
            } else {
                // The size of the type doubles at each level.
                self.tcx.mk_tuple(&[args[0], args[0]])
            };
            Some(vec![
                ("Flat.0".to_owned(), args[0]),
                ("Deep.0".to_owned(), self.nest(grown)),
            ])
        }
    }

    #[test]
    fn a_type_that_grows_at_each_level_refutes_at_the_depth_limit() {
        with_tcx(|tcx: &TyCtxt| {
            let i64t = tcx.mk_int(IntTy::Signed(64));
            let root = tcx.mk_record(DefId(1), &[], Flexivity::Irrelevant);
            // A cell at each level is found: the cycle rule is by type, not
            // by def.
            let rows = [
                (false, NotSyncReason::DepthLimit),
                (true, NotSyncReason::PlainCell),
            ];
            for (cell, reason) in rows {
                let env = GrowEnv { tcx, cell };
                let SyncVerdict::NotSync(w) = wf_arc(&env, env.nest(i64t)) else {
                    panic!("expected NotSync");
                };
                assert_eq!(w.reason, reason);
                // The growth is below a member that lifts.
                let SyncVerdict::NotSync(w) = wf_arc(&env, root) else {
                    panic!("expected NotSync");
                };
                assert_eq!(w.reason, reason);
                assert_eq!(w.path[0], "g");
            }
            let env = GrowEnv { tcx, cell: false };
            let SyncVerdict::NotSync(w) = wf_arc(&env, env.nest(i64t)) else {
                panic!("expected NotSync");
            };
            assert_eq!(w.path.len(), SELECT_DEPTH_LIMIT);
            assert_eq!(
                w.describe(),
                "member `Deep.0.Deep.0.Deep.0.Deep.0.Deep.0.Deep.0.…` is nested in more \
                 instances of one record than the `Sync` check follows"
            );
        });
    }

    #[test]
    fn the_depth_limit_is_met_in_linear_time_for_each_kind_of_leaf() {
        // At level `k` the member `Flat.0` is a tuple tree with `2^k` leaves
        // and `k` different nodes. The check must come to each node one time,
        // whatever the verdict of the leaf is.
        with_tcx(|tcx: &TyCtxt| {
            let env = GrowEnv { tcx, cell: false };
            let node = tcx.mk_record(DefId(2), &[], Flexivity::Irrelevant);
            let leaves = [
                // `Blocked`: a type parameter with no instance in check.
                tcx.mk_generic(crate::semi::ty::GenericId(0)),
                // `Sync` through a cycle that is closed below the leaf.
                tcx.mk_arc(node),
            ];
            for leaf in leaves {
                let SyncVerdict::NotSync(w) = wf_arc(&env, env.nest(leaf)) else {
                    panic!("expected NotSync for {leaf:?}");
                };
                assert_eq!(w.reason, NotSyncReason::DepthLimit, "{leaf:?}");
                assert_eq!(w.path.len(), SELECT_DEPTH_LIMIT, "{leaf:?}");
            }
        });
    }

    #[test]
    fn integers_arrays_and_closures_lift() {
        with_tcx(|tcx: &TyCtxt| {
            let mut env = TestEnv::default();
            let i32t = tcx.mk_int(IntTy::Signed(32));
            let nat = tcx.mk_bigint(BigIntTy::Nat);
            // Each member is not `Sync` as written, and its `Arc` form is
            // well-formed.
            let members = [
                nat,
                tcx.mk_bigint(BigIntTy::Int),
                tcx.mk_array(i32t, &[4]),
                tcx.mk_array(tcx.mk_arc(nat), &[2]),
                tcx.mk_closure(&[i32t], nat),
            ];
            for member in members {
                assert!(lifts_below_arc(&env, member), "{member:?}");
                assert!(
                    matches!(sync_verdict(&env, member), SyncVerdict::NotSync(_)),
                    "{member:?}"
                );
                env.records.insert(
                    DefId(0),
                    (DefaultCap::Shared, Some(vec![("m".into(), member)])),
                );
                let verdict = wf_arc(&env, rec(tcx, 0));
                assert!(
                    matches!(verdict, SyncVerdict::Sync),
                    "{member:?}: {verdict:?}"
                );
            }
        });
    }

    #[test]
    fn a_long_chain_of_different_records_is_not_a_type_that_grows() {
        with_tcx(|tcx: &TyCtxt| {
            let mut env = TestEnv::default();
            let links = 4 * SELECT_DEPTH_LIMIT as u32;
            for def in 0..links {
                let member = match def {
                    0 => tcx.mk_int(IntTy::Signed(32)),
                    _ => rec(tcx, def - 1),
                };
                env.records.insert(
                    DefId(def),
                    (DefaultCap::Shared, Some(vec![("a".into(), member)])),
                );
            }
            let verdict = wf_arc(&env, rec(tcx, links - 1));
            assert!(matches!(verdict, SyncVerdict::Sync), "{verdict:?}");
        });
    }

    #[test]
    fn an_array_element_below_an_arc_lifts() {
        with_tcx(|tcx: &TyCtxt| {
            let mut env = TestEnv::default();
            env.records
                .insert(DefId(0), (DefaultCap::Shared, Some(vec![])));
            let leaf = rec(tcx, 0);
            // `Node { kids: [Nullable<Node>; 4] }`: the element is the record
            // in check, so the cycle rule holds.
            let node = rec(tcx, 1);
            let kids = tcx.mk_array(tcx.mk_nullable(node), &[4]);
            env.records.insert(
                DefId(1),
                (DefaultCap::Shared, Some(vec![("kids".into(), kids)])),
            );
            // As written, an array of a plain box is not `Sync`.
            let leaves = tcx.mk_array(leaf, &[4]);
            assert!(matches!(
                sync_verdict(&env, leaves),
                SyncVerdict::NotSync(_)
            ));
            for inner in [leaves, tcx.mk_array(leaves, &[2]), node] {
                let verdict = wf_arc(&env, inner);
                assert!(
                    matches!(verdict, SyncVerdict::Sync),
                    "{inner:?}: {verdict:?}"
                );
            }
            // An element that does not lift refutes with its path.
            let cells = tcx.mk_array(
                tcx.mk_cell(tcx.mk_int(IntTy::Signed(64)), CellKind::Plain),
                &[2],
            );
            let SyncVerdict::NotSync(w) = wf_arc(&env, cells) else {
                panic!("expected NotSync");
            };
            assert_eq!(w.path, ["the array element"]);
            assert_eq!(w.reason, NotSyncReason::PlainCell);
        });
    }

    #[test]
    fn lifted_recursion_is_coinductively_wf() {
        with_tcx(|tcx: &TyCtxt| {
            let mut env = TestEnv::default();
            // [shared] Tree { kids: Nullable<Forest> },
            // [shared] Forest { head: Tree, tail: Nullable<Forest> }.
            let (tree, forest) = (rec(tcx, 0), rec(tcx, 1));
            env.records.insert(
                DefId(0),
                (
                    DefaultCap::Shared,
                    Some(vec![("kids".into(), tcx.mk_nullable(forest))]),
                ),
            );
            env.records.insert(
                DefId(1),
                (
                    DefaultCap::Shared,
                    Some(vec![
                        ("head".into(), tree),
                        ("tail".into(), tcx.mk_nullable(forest)),
                    ]),
                ),
            );
            assert!(matches!(wf_arc(&env, tree), SyncVerdict::Sync));
            assert!(matches!(wf_arc(&env, forest), SyncVerdict::Sync));
        });
    }

    #[test]
    fn recursive_arc_is_coinductively_wf() {
        with_tcx(|tcx: &TyCtxt| {
            let mut env = TestEnv::default();
            // [shared] Node { v: i64, next: Nullable<Arc<Node>> } — checking
            // wf_arc(Node) re-encounters Arc<Node>; the cycle succeeds.
            let node = rec(tcx, 0);
            env.records.insert(
                DefId(0),
                (
                    DefaultCap::Shared,
                    Some(vec![
                        ("v".into(), tcx.mk_int(IntTy::Signed(64))),
                        ("next".into(), tcx.mk_nullable(tcx.mk_arc(node))),
                    ]),
                ),
            );
            assert!(matches!(wf_arc(&env, node), SyncVerdict::Sync));
            assert!(matches!(
                sync_verdict(&env, tcx.mk_arc(node)),
                SyncVerdict::Sync
            ));
        });
    }

    #[test]
    fn cells_refute_with_their_kind() {
        with_tcx(|tcx: &TyCtxt| {
            let mut env = TestEnv::default();
            let i32t = tcx.mk_int(IntTy::Signed(32));
            env.records.insert(
                DefId(0),
                (
                    DefaultCap::Shared,
                    Some(vec![("c".into(), tcx.mk_cell(i32t, CellKind::Plain))]),
                ),
            );
            let SyncVerdict::NotSync(w) = wf_arc(&env, rec(tcx, 0)) else {
                panic!("expected NotSync");
            };
            assert_eq!(w.reason, NotSyncReason::PlainCell);
            assert_eq!(w.path, vec!["c".to_owned()]);
            assert!(matches!(
                sync_verdict(&env, tcx.mk_cell(i32t, CellKind::Exclusive)),
                SyncVerdict::NotSync(Witness {
                    reason: NotSyncReason::ExclusiveCell,
                    ..
                })
            ));
        });
    }

    #[test]
    fn sync_cells_are_sync_with_sync_elements() {
        with_tcx(|tcx: &TyCtxt| {
            let mut env = TestEnv::default();
            let i32t = tcx.mk_int(IntTy::Signed(32));
            // Atomic cells and lock cells over Sync elements are Sync — the
            // sanctioned primitive for sharing mutable state, no Arc needed.
            for kind in [
                CellKind::Atomic,
                CellKind::Mutex,
                CellKind::Flatlock,
                CellKind::Rwlock,
            ] {
                assert!(
                    matches!(
                        sync_verdict(&env, tcx.mk_cell(i32t, kind)),
                        SyncVerdict::Sync
                    ),
                    "{kind:?}"
                );
            }
            // A lock cell over a bare shared record refutes through the
            // element: the lock guards the slot, not the element's counts
            // (Mutex<Rc>-analog no, Mutex<Arc> yes).
            env.records
                .insert(DefId(0), (DefaultCap::Shared, Some(vec![])));
            let bare = rec(tcx, 0);
            let SyncVerdict::NotSync(w) = sync_verdict(&env, tcx.mk_cell(bare, CellKind::Mutex))
            else {
                panic!("expected NotSync");
            };
            assert_eq!(w.path, vec!["the `Mutex` element".to_owned()]);
            assert_eq!(w.reason, NotSyncReason::NonAtomicBox);
            assert!(matches!(
                sync_verdict(&env, tcx.mk_cell(tcx.mk_arc(bare), CellKind::Mutex)),
                SyncVerdict::Sync
            ));
            // The composition direction: an Arc'd record holding a sync-cell
            // member is well-formed — interior mutability behind an arc.
            env.records.insert(
                DefId(1),
                (
                    DefaultCap::Shared,
                    Some(vec![("m".into(), tcx.mk_cell(i32t, CellKind::Mutex))]),
                ),
            );
            assert!(matches!(wf_arc(&env, rec(tcx, 1)), SyncVerdict::Sync));
        });
    }

    #[test]
    fn incomplete_records_block() {
        with_tcx(|tcx: &TyCtxt| {
            let mut env = TestEnv::default();
            env.records.insert(DefId(0), (DefaultCap::Shared, None));
            assert!(matches!(wf_arc(&env, rec(tcx, 0)), SyncVerdict::Blocked));
            // Unknown def: also blocked (error recovery).
            assert!(matches!(
                sync_verdict(&env, rec(tcx, 9)),
                SyncVerdict::Blocked
            ));
        });
    }
}
