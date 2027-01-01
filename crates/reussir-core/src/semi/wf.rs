//! Type checks after record collection and after substitution.

use reussir_syntax::kind::{Resolver, TokenKey};

use super::const_eval::{CONST_TYS, NonConstField, const_ty_rejection};
use super::ctxt::{Elaborator, contains_kernel_value};
use super::externs::table::Records;
use super::traits::sync::{SyncEnv, SyncVerdict, Witness, sync_verdict, wf_arc};
use super::ty::{CellKind, Ty, TyKind, scalable_storage_rejection};
use super::ty_eval::{
    self, ElabSyncEnv, arc_inner_rejection, atomic_cell_element_rejection, lock_cell_slot_rejection,
};
use crate::surface::Span;

pub(crate) trait WfEnv<'tcx>: SyncEnv<'tcx> {
    fn defer(&self, ty: Ty<'tcx>) -> bool;
    fn report(&self, error: Error<'tcx>) -> Option<String>;
}

pub(crate) enum Error<'tcx> {
    ArcKind(&'static str),
    ArcSync(Ty<'tcx>, Witness<'tcx>),
    CellKind(CellKind, Ty<'tcx>, &'static str),
    CellSync(CellKind, Ty<'tcx>, Witness<'tcx>),
    Kernel(&'static str),
    Future,
    ConstSeq(Ty<'tcx>, NonConstField<'tcx>),
    Unresolved,
    Storage(&'static str),
    DeviceElement,
    Placement,
    TensorElement,
    ArrayElement(&'static str),
}

impl<'tcx> WfEnv<'tcx> for ElabSyncEnv<'_, '_, 'tcx> {
    fn defer(&self, ty: Ty<'tcx>) -> bool {
        ty.any(&mut Ty::is_open)
    }

    fn report(&self, error: Error<'tcx>) -> Option<String> {
        Some(match error {
            // Type evaluation checks these rules at the annotation.
            Error::ArcKind(_)
            | Error::Storage(_)
            | Error::DeviceElement
            | Error::Placement
            | Error::TensorElement
            | Error::ArrayElement(_)
            | Error::Unresolved => return None,
            Error::ArcSync(inner, w) => format!(
                "`Arc<{}>` is ill-formed: {}; every member of an `Arc` inner must be `Sync`",
                self.el.ty_display(inner),
                w.describe()
            ),
            Error::CellKind(kind, elem, what) => format!(
                "`{}<{}>` is ill-formed: the element is {what}",
                kind.surface_name(),
                self.el.ty_display(elem)
            ),
            Error::CellSync(kind, elem, w) => format!(
                "`{}<{}>` is ill-formed: {}; the element of a \
                 lock-guarded cell must be `Sync` — the lock protects \
                 the stored slot, while clones of the element leave \
                 the critical section",
                kind.surface_name(),
                self.el.ty_display(elem),
                w.describe()
            ),
            Error::Kernel(position) => {
                format!("{position} cannot contain a scope-confined kernel value")
            }
            Error::Future => "`Future` payload must be a Tensor type".into(),
            Error::ConstSeq(elem, part) => format!(
                "`ConstSeq` requires a constant element type ({CONST_TYS}), found {}",
                self.el.non_const_ty_display(elem, &part)
            ),
        })
    }
}

#[derive(Clone, Copy)]
pub(crate) enum Site {
    /// Type evaluation already checked each child at its own span.
    Annotation,
    Declaration,
    Instance {
        inside_kernel: bool,
    },
}

impl<'tcx> Elaborator<'_, 'tcx> {
    pub(super) fn check_wf(&mut self, ty: Ty<'tcx>, span: Option<Span>, site: Site) {
        let env = ElabSyncEnv { el: self };
        for (_, message) in check(&env, ty, site, &self.records, self.resolver) {
            self.error(span, message);
        }
    }
}

/// Return errors in traversal order. A kernel escape belongs to the position.
/// Other errors belong to the type and need only one report per instance.
pub(crate) fn check<'tcx>(
    env: &impl WfEnv<'tcx>,
    ty: Ty<'tcx>,
    site: Site,
    records: &Records<'_, 'tcx>,
    resolver: &dyn Resolver<TokenKey>,
) -> Vec<(Option<Ty<'tcx>>, String)> {
    let mut errors = Vec::new();
    let mut visit = |ty: Ty<'tcx>| {
        let mut report = |error| {
            let key = (!matches!(error, Error::Kernel(_))).then_some(ty);
            if let Some(message) = env.report(error) {
                errors.push((key, message));
            }
        };
        let ground = matches!(site, Site::Instance { .. });
        if ground && let Some(reason) = scalable_storage_rejection(ty) {
            report(Error::Storage(reason));
        }
        let cap = |def| env.default_cap(def);
        match *ty.kind() {
            TyKind::Arc(inner) if !env.defer(inner) => {
                if let Some(kind) = arc_inner_rejection(cap, inner) {
                    report(Error::ArcKind(kind));
                } else {
                    match wf_arc(env, inner) {
                        SyncVerdict::Sync => {}
                        SyncVerdict::Blocked => report(Error::Unresolved),
                        SyncVerdict::NotSync(w) => report(Error::ArcSync(inner, w)),
                    }
                }
            }
            TyKind::Cell { elem, kind } if !env.defer(elem) => {
                if contains_kernel_value(elem) {
                    report(Error::Kernel("a cell"));
                    if !ground {
                        return;
                    }
                }
                match kind {
                    CellKind::Plain | CellKind::Exclusive => {}
                    CellKind::Atomic => {
                        if let Some(why) = atomic_cell_element_rejection(elem) {
                            report(Error::CellKind(kind, elem, why));
                        }
                    }
                    CellKind::Mutex | CellKind::Flatlock | CellKind::Rwlock => {
                        if let Some(why) = lock_cell_slot_rejection(cap, elem) {
                            report(Error::CellKind(kind, elem, why));
                        } else {
                            match sync_verdict(env, elem) {
                                SyncVerdict::Sync => {}
                                SyncVerdict::Blocked => report(Error::Unresolved),
                                SyncVerdict::NotSync(w) => report(Error::CellSync(kind, elem, w)),
                            }
                        }
                    }
                }
            }
            TyKind::Future(payloads) => {
                if ground && payloads.is_empty() {
                    report(Error::Future);
                }
                for &p in payloads {
                    if !env.defer(p) && ty_eval::future_payload_rejection(p).is_some() {
                        report(Error::Future);
                    }
                }
            }
            TyKind::ConstSeq(elem) if !env.defer(elem) => {
                let sym = |key| resolver.try_resolve(key).unwrap_or("?").to_owned();
                if (ground || !matches!(elem.kind(), TyKind::ConstSeq(_)))
                    && let Err(part) = const_ty_rejection(records, &sym, elem)
                    && (ground || !(part.ty.is_open() || matches!(part.ty.kind(), TyKind::Bottom)))
                {
                    report(Error::ConstSeq(elem, part));
                }
            }
            // Type evaluation checks these rules at the original annotation.
            TyKind::Tuple(fields) if ground => {
                if matches!(
                    site,
                    Site::Instance {
                        inside_kernel: false
                    }
                ) && contains_kernel_value(ty)
                {
                    report(Error::Kernel("a host tuple"));
                }
                if let Some(why) = fields
                    .iter()
                    .find_map(|&t| ty_eval::tuple_element_rejection(t))
                {
                    report(Error::Storage(why));
                }
            }
            TyKind::DevArray {
                elem, placement, ..
            } if ground => {
                if !ty_eval::device_element_supported(elem) {
                    report(Error::DeviceElement);
                }
                let valid = match *placement.kind() {
                    TyKind::DefaultPlacement => true,
                    TyKind::Record { def, args, .. } => {
                        args.is_empty() && records.get(&def).is_some_and(|r| r.placement.is_some())
                    }
                    _ => false,
                };
                if !valid {
                    report(Error::Placement);
                }
            }
            TyKind::Nullable(inner) if ground && contains_kernel_value(inner) => {
                report(Error::Kernel("a nullable wrapper"));
            }
            TyKind::Tensor { elem, .. }
                if ground && ty_eval::tensor_element_rejection(elem).is_some() =>
            {
                report(Error::TensorElement);
            }
            TyKind::Array { elem, .. } if ground => {
                if contains_kernel_value(elem) {
                    report(Error::Kernel("a host array"));
                }
                if let Some(why) = ty_eval::array_element_rejection(cap, elem) {
                    report(Error::ArrayElement(why));
                }
            }
            _ if ty.is_open() && !env.defer(ty) => report(Error::Unresolved),
            _ => {}
        }
    };
    match site {
        Site::Annotation => visit(ty),
        _ => ty.walk(&mut visit),
    }
    errors
}
