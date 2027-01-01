//! Structural traversal of typed HIR and MIR.
//!
//! Derives process fields in declaration order. `#[visit(skip)]` leaves a field
//! unchanged. On a type, `#[visit(expr)]` selects the `visit_expr` and
//! `fold_expr` methods. Call `super_visit_with` or `super_fold_with` from a
//! method to process the fields of that node.
//!
//! Each field needs a traversal implementation or an explicit exclusion.
//!
//! ```compile_fail,E0277
//! use reussir_core::ir::IrVisitable;
//! struct Metadata;
//! #[derive(IrVisitable)]
//! struct Node { extra: Metadata }
//! ```
//!
//! ```
//! use reussir_core::ir::IrVisitable;
//! struct Metadata;
//! #[derive(IrVisitable)]
//! struct Node { #[visit(skip)] extra: Metadata }
//! ```

use std::ops::ControlFlow;

pub use reussir_ir_macros::{IrFoldable, IrVisitable};
use reussir_syntax::kind::TokenKey;

use crate::full::mir;
use crate::literal::Integer;
use crate::semi::const_eval::ConstValue;
use crate::semi::hir;
use crate::semi::traits::TraitId;
use crate::semi::ty::{DefId, GenericId, Ty, TyCtxt};
use crate::surface::Visibility;
use crate::utils::string::StringToken;

/// The borrow of an IR node can be shorter than the lifetime of its types.
pub trait IrVisitable<'ir, 'tcx: 'ir> {
    fn visit_with<V: IrVisitor<'ir, 'tcx>>(&'ir self, visitor: &mut V) -> ControlFlow<V::Break> {
        self.super_visit_with(visitor)
    }

    fn super_visit_with<V: IrVisitor<'ir, 'tcx>>(
        &'ir self,
        visitor: &mut V,
    ) -> ControlFlow<V::Break>;
}

/// Inspect IR. A break stops the traversal at once.
pub trait IrVisitor<'ir, 'tcx: 'ir>: Sized {
    type Break;
    /// Use `TyCtxt<'tcx>` for type operations and `()` for structural walks.
    type Context: ?Sized;
    fn tcx(&self) -> &Self::Context;

    fn visit_expr(&mut self, expr: &'ir hir::Expr<'tcx>) -> ControlFlow<Self::Break> {
        expr.super_visit_with(self)
    }

    fn visit_expr_kind(&mut self, kind: &'ir hir::ExprKind<'tcx>) -> ControlFlow<Self::Break> {
        kind.super_visit_with(self)
    }

    fn visit_mir_expr(&mut self, expr: &'ir mir::Expr<'tcx>) -> ControlFlow<Self::Break> {
        expr.super_visit_with(self)
    }

    fn visit_const(&mut self, value: &'ir ConstValue<'tcx>) -> ControlFlow<Self::Break> {
        value.super_visit_with(self)
    }

    /// Process one type occurrence. Use `Ty::walk` to examine its components.
    fn visit_ty(&mut self, _ty: Ty<'tcx>) -> ControlFlow<Self::Break> {
        ControlFlow::Continue(())
    }

    fn visit_generic(&mut self, _id: GenericId) -> ControlFlow<Self::Break> {
        ControlFlow::Continue(())
    }

    fn visit_trait_id(&mut self, _id: TraitId) -> ControlFlow<Self::Break> {
        ControlFlow::Continue(())
    }

    fn visit_def(&mut self, _id: DefId) -> ControlFlow<Self::Break> {
        ControlFlow::Continue(())
    }

    fn visit_string(&mut self, _token: StringToken) -> ControlFlow<Self::Break> {
        ControlFlow::Continue(())
    }
}

/// Rebuild HIR with the result of each field's fold.
pub trait IrFoldable<'tcx>: Sized {
    fn fold_with<F: IrFolder<'tcx>>(self, folder: &mut F) -> Self {
        self.super_fold_with(folder)
    }

    fn super_fold_with<F: IrFolder<'tcx>>(self, folder: &mut F) -> Self;
}

pub trait IrFolder<'tcx>: Sized {
    fn tcx(&self) -> &TyCtxt<'tcx>;

    fn fold_expr(&mut self, expr: hir::Expr<'tcx>) -> hir::Expr<'tcx> {
        expr.super_fold_with(self)
    }

    fn fold_expr_kind(&mut self, kind: hir::ExprKind<'tcx>) -> hir::ExprKind<'tcx> {
        kind.super_fold_with(self)
    }

    fn fold_const(&mut self, value: ConstValue<'tcx>) -> ConstValue<'tcx> {
        value.super_fold_with(self)
    }

    fn fold_const_seq(&mut self, values: &'tcx [ConstValue<'tcx>]) -> &'tcx [ConstValue<'tcx>] {
        values.super_fold_with(self)
    }

    fn fold_ty(&mut self, ty: Ty<'tcx>) -> Ty<'tcx> {
        ty
    }
    fn fold_generic(&mut self, id: GenericId) -> GenericId {
        id
    }
    fn fold_trait_id(&mut self, id: TraitId) -> TraitId {
        id
    }
    fn fold_def(&mut self, id: DefId) -> DefId {
        id
    }
    fn fold_string(&mut self, token: StringToken) -> StringToken {
        token
    }
}

macro_rules! leaf {
    ($ty:ty $(, $visit:ident, $fold:ident)?) => {
        impl<'ir, 'tcx: 'ir> IrVisitable<'ir, 'tcx> for $ty {
            $(
                fn visit_with<V: IrVisitor<'ir, 'tcx>>(&'ir self, v: &mut V) -> ControlFlow<V::Break> {
                    v.$visit(*self)
                }
            )?
            fn super_visit_with<V: IrVisitor<'ir, 'tcx>>(&'ir self, _: &mut V) -> ControlFlow<V::Break> {
                ControlFlow::Continue(())
            }
        }
        impl<'tcx> IrFoldable<'tcx> for $ty {
            $(
                fn fold_with<F: IrFolder<'tcx>>(self, f: &mut F) -> Self {
                    f.$fold(self)
                }
            )?
            fn super_fold_with<F: IrFolder<'tcx>>(self, _: &mut F) -> Self { self }
        }
    };
}

leaf!(Ty<'tcx>, visit_ty, fold_ty);
leaf!(GenericId, visit_generic, fold_generic);
leaf!(TraitId, visit_trait_id, fold_trait_id);
leaf!(DefId, visit_def, fold_def);
leaf!(StringToken, visit_string, fold_string);

// Metadata in tuples with IR fields.
leaf!(bool);
leaf!(u32);
leaf!(Integer);
leaf!(TokenKey);
leaf!(Visibility);
leaf!(hir::VarId);
leaf!(hir::IntRange<'tcx>);
leaf!(String);

impl<'tcx> IrFoldable<'tcx> for &'tcx Integer {
    fn super_fold_with<F: IrFolder<'tcx>>(self, _: &mut F) -> Self {
        self
    }
}

impl<'tcx> IrFoldable<'tcx> for &'tcx [ConstValue<'tcx>] {
    fn fold_with<F: IrFolder<'tcx>>(self, folder: &mut F) -> Self {
        folder.fold_const_seq(self)
    }
    fn super_fold_with<F: IrFolder<'tcx>>(self, folder: &mut F) -> Self {
        let values = self.to_vec().fold_with(folder);
        folder.tcx().alloc(values).as_slice()
    }
}

impl<'ir, 'tcx: 'ir, T: IrVisitable<'ir, 'tcx> + ?Sized> IrVisitable<'ir, 'tcx> for &T {
    fn super_visit_with<V: IrVisitor<'ir, 'tcx>>(&'ir self, v: &mut V) -> ControlFlow<V::Break> {
        (**self).visit_with(v)
    }
}

impl<'ir, 'tcx: 'ir, T: IrVisitable<'ir, 'tcx>> IrVisitable<'ir, 'tcx> for Box<T> {
    fn super_visit_with<V: IrVisitor<'ir, 'tcx>>(&'ir self, v: &mut V) -> ControlFlow<V::Break> {
        (**self).visit_with(v)
    }
}

impl<'tcx, T: IrFoldable<'tcx>> IrFoldable<'tcx> for Box<T> {
    fn super_fold_with<F: IrFolder<'tcx>>(self, f: &mut F) -> Self {
        Box::new((*self).fold_with(f))
    }
}

macro_rules! sequence {
    ($ty:ty) => {
        impl<'ir, 'tcx: 'ir, T: IrVisitable<'ir, 'tcx>> IrVisitable<'ir, 'tcx> for $ty {
            fn super_visit_with<V: IrVisitor<'ir, 'tcx>>(
                &'ir self,
                v: &mut V,
            ) -> ControlFlow<V::Break> {
                self.iter().try_for_each(|item| item.visit_with(v))
            }
        }
    };
}
sequence!([T]);
sequence!(Vec<T>);
sequence!(Option<T>);

impl<'tcx, T: IrFoldable<'tcx>> IrFoldable<'tcx> for Vec<T> {
    fn super_fold_with<F: IrFolder<'tcx>>(self, f: &mut F) -> Self {
        self.into_iter().map(|item| item.fold_with(f)).collect()
    }
}

impl<'tcx, T: IrFoldable<'tcx>> IrFoldable<'tcx> for Option<T> {
    fn super_fold_with<F: IrFolder<'tcx>>(self, f: &mut F) -> Self {
        self.map(|item| item.fold_with(f))
    }
}

macro_rules! tuple {
    ($($ty:ident: $index:tt),*) => {
        impl<'ir, 'tcx: 'ir, $($ty: IrVisitable<'ir, 'tcx>),*> IrVisitable<'ir, 'tcx> for ($($ty,)*) {
            fn super_visit_with<V: IrVisitor<'ir, 'tcx>>(&'ir self, v: &mut V) -> ControlFlow<V::Break> {
                $(self.$index.visit_with(v)?;)*
                ControlFlow::Continue(())
            }
        }
        impl<'tcx, $($ty: IrFoldable<'tcx>),*> IrFoldable<'tcx> for ($($ty,)*) {
            fn super_fold_with<F: IrFolder<'tcx>>(self, f: &mut F) -> Self {
                ($(self.$index.fold_with(f),)*)
            }
        }
    };
}
tuple!(A: 0, B: 1);
tuple!(A: 0, B: 1, C: 2);
tuple!(A: 0, B: 1, C: 2, D: 3);

struct Expressions<F>(F);

impl<'ir, 'tcx: 'ir, F: FnMut(&'ir hir::Expr<'tcx>)> IrVisitor<'ir, 'tcx> for Expressions<F> {
    type Context = ();
    type Break = std::convert::Infallible;
    fn tcx(&self) -> &() {
        &()
    }
    fn visit_expr(&mut self, expr: &'ir hir::Expr<'tcx>) -> ControlFlow<Self::Break> {
        self.0(expr);
        expr.super_visit_with(self)
    }
}

/// Visit HIR expressions in pre-order.
pub(crate) fn visit_exprs<'ir, 'tcx>(
    expr: &'ir hir::Expr<'tcx>,
    f: impl FnMut(&'ir hir::Expr<'tcx>),
) {
    let ControlFlow::Continue(()) = expr.visit_with(&mut Expressions(f));
}

struct MirExpressions<F>(F);

impl<'ir, 'tcx: 'ir, B, F: FnMut(&'ir mir::Expr<'tcx>) -> ControlFlow<B>> IrVisitor<'ir, 'tcx>
    for MirExpressions<F>
{
    type Context = ();
    type Break = B;
    fn tcx(&self) -> &() {
        &()
    }
    fn visit_mir_expr(&mut self, expr: &'ir mir::Expr<'tcx>) -> ControlFlow<B> {
        self.0(expr)?;
        expr.super_visit_with(self)
    }
}

/// Visit MIR expressions in pre-order until the callback returns a break.
pub fn try_visit_mir_exprs<'ir, 'tcx: 'ir, B>(
    root: &'ir impl IrVisitable<'ir, 'tcx>,
    f: impl FnMut(&'ir mir::Expr<'tcx>) -> ControlFlow<B>,
) -> ControlFlow<B> {
    root.visit_with(&mut MirExpressions(f))
}

pub fn visit_mir_exprs<'ir, 'tcx: 'ir>(
    root: &'ir impl IrVisitable<'ir, 'tcx>,
    mut f: impl FnMut(&'ir mir::Expr<'tcx>),
) {
    let ControlFlow::Continue(()) = try_visit_mir_exprs(root, |e| {
        f(e);
        ControlFlow::<std::convert::Infallible>::Continue(())
    });
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn break_stops_before_the_next_sibling() {
        crate::with_tcx(|tcx| {
            let leaf = |id| mir::Expr {
                id: hir::ExprId(id),
                kind: mir::ExprKind::ConstBool(false),
                span: None,
                ty: tcx.mk_bool(),
            };
            let expr = mir::Expr {
                kind: mir::ExprKind::Tuple(tcx.alloc_slice(&[leaf(1), leaf(2)])),
                ..leaf(0)
            };
            let mut seen = Vec::new();
            let result = try_visit_mir_exprs(&expr, |e| {
                seen.push(e.id.0);
                if e.id.0 == 1 {
                    ControlFlow::Break(e.id)
                } else {
                    ControlFlow::Continue(())
                }
            });
            assert_eq!(result, ControlFlow::Break(hir::ExprId(1)));
            assert_eq!(seen, [0, 1]);
        });
    }

    #[test]
    fn fold_visits_arena_constants_and_preserves_expression_ids() {
        struct Replace<'a, 'tcx>(&'a TyCtxt<'tcx>);
        impl<'tcx> IrFolder<'tcx> for Replace<'_, 'tcx> {
            fn tcx(&self) -> &TyCtxt<'tcx> {
                self.0
            }
            fn fold_ty(&mut self, ty: Ty<'tcx>) -> Ty<'tcx> {
                assert_eq!(ty.super_fold_with(self), ty);
                if ty == self.0.mk_bool() {
                    self.0.mk_char()
                } else {
                    ty.map_children(self.0, |child| self.fold_ty(child))
                }
            }
        }
        crate::with_tcx(|tcx| {
            let nested = |elem| tcx.mk_const_seq(tcx.mk_const_seq(elem));
            let elements = |elem| {
                [ConstValue::Seq {
                    elem,
                    elems: vec![],
                }]
            };
            let original = tcx.alloc(elements(tcx.mk_bool()));
            let expr = hir::Expr {
                kind: hir::ExprKind::ConstSeq(original),
                ty: nested(tcx.mk_bool()),
                span: None,
                id: hir::ExprId(42),
            };
            let folded = expr.fold_with(&mut Replace(tcx));
            assert_eq!(folded.ty, nested(tcx.mk_char()));
            assert_eq!(folded.id, hir::ExprId(42));
            let hir::ExprKind::ConstSeq(values) = folded.kind else {
                panic!()
            };
            assert_eq!(values, elements(tcx.mk_char()));
            assert_eq!(original, &elements(tcx.mk_bool()));
        });
    }
}
