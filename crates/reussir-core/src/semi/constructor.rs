//! Resolve constructor arguments and patterns to declaration order.

use reussir_syntax::kind::TokenKey;

use super::ctxt::{Elaborator, RecordFields};
use super::ty::Ty;
use crate::surface::{CtorCall, CtorForm, CtorPat, Expr, Span};
use crate::surface::{Path, Type};

#[derive(Clone, Copy)]
pub(super) enum CtorArgs<'s> {
    Unit,
    Tuple(&'s [Expr]),
    Named(&'s [(TokenKey, Expr)]),
}

impl<'s> From<&'s CtorCall> for CtorArgs<'s> {
    fn from(call: &'s CtorCall) -> Self {
        call.args.as_deref().map_or(Self::Unit, Self::Named)
    }
}

impl<'s> CtorArgs<'s> {
    pub fn expr(self, i: usize) -> &'s Expr {
        match self {
            Self::Unit => unreachable!("unit constructors have no fields"),
            Self::Tuple(args) => &args[i],
            Self::Named(args) => &args[i].1,
        }
    }
}

pub(super) enum CtorUse<'s> {
    Call(CtorArgs<'s>),
    Pattern(&'s CtorPat),
}

impl RecordFields<'_> {
    pub(super) fn struct_form(&self) -> CtorForm {
        match self {
            Self::Unit => CtorForm::Unit,
            Self::Unnamed(_) => CtorForm::Tuple,
            Self::Named(_) => CtorForm::Named(()),
            Self::Variants(_) | Self::Opaque => unreachable!("expected a struct constructor"),
        }
    }
}

/// The argument for each tuple field. A rest pattern can skip zero or more fields.
pub(super) fn tuple_indices(n: usize, len: usize, rest: Option<usize>) -> Vec<Option<usize>> {
    let mut indices = vec![None; n];
    for i in 0..len.min(n) {
        let skip = if rest.is_some_and(|r| i >= r) {
            n.saturating_sub(len)
        } else {
            0
        };
        indices[i + skip] = Some(i);
    }
    indices
}

impl<'tcx> Elaborator<'_, 'tcx> {
    /// In an impl, `Self` and `Self::Variant` use the applied receiver type.
    pub(super) fn ctor_alias(&self, path: &Path) -> Option<Ty<'tcx>> {
        let alias = self.self_alias?;
        let head = match path.segments.as_slice() {
            [] => path.basename,
            [head] => *head,
            _ => return None,
        };
        (self.sym(head) == "Self").then_some(alias)
    }

    pub(super) fn check_ctor_arity(
        &mut self,
        name: TokenKey,
        supplied: usize,
        expected: usize,
        span: Option<Span>,
    ) {
        if supplied != 0 && supplied != expected {
            self.error(
                span,
                format!(
                    "`{}` expects {expected} type argument(s), got {supplied}",
                    self.sym(name)
                ),
            );
        }
    }

    /// Check a path against a known type. An underscore leaves that argument inferred.
    pub(super) fn check_ctor_path_args(
        &mut self,
        path: &Path,
        supplied: &[Option<Type>],
        ty: Ty<'tcx>,
        args: &[Ty<'tcx>],
        span: Option<Span>,
    ) {
        if let Some(alias) = self.ctor_alias(path) {
            self.check_ctor_arity(path.basename, supplied.len(), 0, span);
            self.expect(alias, ty, span);
        } else if !supplied.is_empty() {
            self.check_ctor_arity(path.basename, supplied.len(), args.len(), span);
            for (arg, &actual) in supplied.iter().zip(args) {
                if let Some(t) = arg {
                    let written = self.eval_type(t);
                    self.expect(written, actual, span);
                }
            }
        }
    }

    /// Return one argument index per declared field and report invalid uses.
    /// Skipped fields are wildcards in patterns and errors in expressions.
    pub(super) fn match_ctor_fields<T>(
        &mut self,
        name: TokenKey,
        declared: CtorForm,
        fields: &[(Option<TokenKey>, T)],
        supplied: CtorUse<'_>,
        span: Option<Span>,
    ) -> (Vec<Option<usize>>, bool) {
        let (form, len, rest) = match supplied {
            CtorUse::Call(CtorArgs::Unit) => (CtorForm::Unit, 0, None),
            CtorUse::Call(CtorArgs::Tuple(args)) => (CtorForm::Tuple, args.len(), None),
            CtorUse::Call(CtorArgs::Named(args)) => (CtorForm::Named(()), args.len(), None),
            CtorUse::Pattern(p) => (p.form, p.args.len(), p.rest),
        };
        let n = fields.len();
        let mut valid = len == n || (len < n && rest.is_some());
        if !valid {
            self.error(
                span,
                format!("`{}` expects {n} field(s), got {len}", self.sym(name)),
            );
        }
        if !matches!(form, CtorForm::Named(())) {
            if form != declared {
                let hint = match declared {
                    CtorForm::Unit => "is a unit constructor. Use its path without parentheses",
                    CtorForm::Tuple => "requires parentheses around its arguments",
                    CtorForm::Named(()) => "requires braces and field names",
                };
                self.error(span, format!("`{}` {hint}", self.sym(name)));
                valid = false;
            }
            return (tuple_indices(n, len, rest), valid);
        }

        let mut indices = vec![None; n];
        for i in 0..len {
            let label = match supplied {
                CtorUse::Call(CtorArgs::Named(args)) => args[i].0,
                CtorUse::Pattern(p) => p.args[i].field.expect("named field pattern"),
                _ => unreachable!("braces require labels"),
            };
            let index = match declared {
                CtorForm::Named(()) => fields.iter().position(|f| f.0 == Some(label)),
                CtorForm::Tuple => self.sym(label).parse::<usize>().ok().filter(|&i| i < n),
                CtorForm::Unit => None,
            };
            let Some(index) = index else {
                let hint = if declared == CtorForm::Tuple {
                    ". Use parentheses for positional arguments"
                } else {
                    ""
                };
                self.error(
                    span,
                    format!(
                        "`{}` has no field `{}`{hint}",
                        self.sym(name),
                        self.sym(label)
                    ),
                );
                valid = false;
                continue;
            };
            if indices[index].replace(i).is_some() {
                self.error(
                    span,
                    format!("field `{}` is given more than once", self.sym(label)),
                );
                valid = false;
            }
        }
        if rest.is_none() {
            for (i, arg) in indices.iter().enumerate() {
                if arg.is_none() {
                    let label = fields[i]
                        .0
                        .map_or_else(|| i.to_string(), |n| self.sym(n).to_owned());
                    self.error(span, format!("missing field `{label}`"));
                    valid = false;
                }
            }
        }
        (indices, valid)
    }
}
