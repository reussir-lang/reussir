//! The cache of the debug types of a module.

use std::cell::{Cell, RefCell};

use reussir_backend::melior::ir::Attribute;
use reussir_core::full::mir;
use reussir_core::semi::ty::Ty;
use rustc_hash::FxHashMap;

/// The debug types of a module, by MIR type.
///
/// Record types can share a field type, so the types of a program form a DAG.
/// The cache keeps each debug type, so each type is built once.
///
/// A record that reaches itself has a placeholder at the recursion point. A
/// debug type that holds the placeholder of an enclosing record is correct
/// only inside that record, so the cache does not keep it.
pub(in crate::lower) struct DebugTypeCache<'c, 'tcx> {
    kept: RefCell<FxHashMap<Ty<'tcx>, Option<Attribute<'c>>>>,
    /// The records that are being built, outermost first.
    open: RefCell<Vec<mir::Symbol>>,
    /// The lowest index in `open` that a placeholder refers to in the type
    /// being built, or `usize::MAX`.
    outermost_placeholder: Cell<usize>,
}

impl<'c, 'tcx> DebugTypeCache<'c, 'tcx> {
    pub(in crate::lower) fn new() -> Self {
        DebugTypeCache {
            kept: RefCell::new(FxHashMap::default()),
            open: RefCell::new(Vec::new()),
            outermost_placeholder: Cell::new(usize::MAX),
        }
    }

    /// Returns the debug type of `ty`. Calls `build` if the cache does not
    /// hold it.
    pub(in crate::lower) fn get_or_build(
        &self,
        ty: Ty<'tcx>,
        build: impl FnOnce() -> Option<Attribute<'c>>,
    ) -> Option<Attribute<'c>> {
        if let Some(&attr) = self.kept.borrow().get(&ty) {
            return attr;
        }
        let depth = self.open.borrow().len();
        let enclosing = self.outermost_placeholder.replace(usize::MAX);
        let attr = build();
        let outermost = self.outermost_placeholder.get();
        self.outermost_placeholder.set(enclosing.min(outermost));
        // The records at `depth` and above were opened by `build`, so the
        // type contains them.
        if outermost >= depth {
            self.kept.borrow_mut().insert(ty, attr);
        }
        attr
    }

    /// Calls `build` while the record `symbol` is open. Returns `None` if the
    /// record is open already: the caller then emits a placeholder.
    pub(in crate::lower) fn build_record<T>(
        &self,
        symbol: mir::Symbol,
        build: impl FnOnce() -> T,
    ) -> Option<T> {
        let index = self.open.borrow().iter().position(|&s| s == symbol);
        if let Some(index) = index {
            let outermost = self.outermost_placeholder.get().min(index);
            self.outermost_placeholder.set(outermost);
            return None;
        }
        self.open.borrow_mut().push(symbol);
        let built = build();
        self.open.borrow_mut().pop();
        Some(built)
    }
}
