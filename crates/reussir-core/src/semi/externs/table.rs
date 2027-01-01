//! The tables of the checker that also have the items of the loaded packages.

use std::ops::Index;
use std::rc::Rc;

use rustc_hash::FxHashMap;

use super::items::ExternItems;
use crate::semi::ctxt::{FuncProto, Record};
use crate::semi::ty::DefId;

pub type Records<'a, 'tcx> = Items<'a, 'tcx, Record<'tcx>>;
pub type Protos<'a, 'tcx> = Items<'a, 'tcx, FuncProto<'tcx>>;

/// The items of one kind by [`DefId`]. A lookup makes the item of a loaded package
/// at its first use. The iterators have only the items of this package.
pub struct Items<'a, 'tcx, T> {
    own: FxHashMap<DefId, T>,
    externs: Option<Rc<ExternItems<'a, 'tcx>>>,
}

/// An item that [`ExternItems`] can make.
pub trait FromInterface<'tcx>: Sized {
    fn get<'s>(externs: &'s ExternItems<'_, 'tcx>, def: DefId) -> Option<&'s Self>;
}

impl<'tcx> FromInterface<'tcx> for Record<'tcx> {
    fn get<'s>(externs: &'s ExternItems<'_, 'tcx>, def: DefId) -> Option<&'s Self> {
        externs.record(def)
    }
}

impl<'tcx> FromInterface<'tcx> for FuncProto<'tcx> {
    fn get<'s>(externs: &'s ExternItems<'_, 'tcx>, def: DefId) -> Option<&'s Self> {
        externs.proto(def)
    }
}

impl<'a, 'tcx, T> Items<'a, 'tcx, T> {
    pub(super) fn set_externs(&mut self, externs: Rc<ExternItems<'a, 'tcx>>) {
        self.externs = Some(externs);
    }

    pub fn insert(&mut self, def: DefId, item: T) -> Option<T> {
        debug_assert!(!def.is_extern());
        self.own.insert(def, item)
    }

    /// An item of this package.
    pub fn get_mut(&mut self, def: &DefId) -> Option<&mut T> {
        self.own.get_mut(def)
    }

    pub fn retain(&mut self, keep: impl FnMut(&DefId, &mut T) -> bool) {
        self.own.retain(keep);
    }

    pub fn iter(&self) -> impl Iterator<Item = (&DefId, &T)> {
        self.own.iter()
    }

    pub fn keys(&self) -> impl Iterator<Item = &DefId> {
        self.own.keys()
    }

    pub fn values(&self) -> impl Iterator<Item = &T> {
        self.own.values()
    }
}

impl<'tcx, T: FromInterface<'tcx>> Items<'_, 'tcx, T> {
    pub fn get(&self, def: &DefId) -> Option<&T> {
        match def.is_extern() {
            true => T::get(self.externs.as_deref()?, *def),
            false => self.own.get(def),
        }
    }

    pub fn contains_key(&self, def: &DefId) -> bool {
        self.get(def).is_some()
    }
}

impl<'tcx, T: FromInterface<'tcx>> Index<&DefId> for Items<'_, 'tcx, T> {
    type Output = T;

    fn index(&self, def: &DefId) -> &T {
        self.get(def).expect("the table has the item")
    }
}

impl<T> Default for Items<'_, '_, T> {
    fn default() -> Self {
        Self {
            own: FxHashMap::default(),
            externs: None,
        }
    }
}

impl<T> FromIterator<(DefId, T)> for Items<'_, '_, T> {
    fn from_iter<I: IntoIterator<Item = (DefId, T)>>(items: I) -> Self {
        Self {
            own: items.into_iter().collect(),
            externs: None,
        }
    }
}
