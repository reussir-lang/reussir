//! Types and constants in text and binary HIR and MIR.

use pprint::Doc;
use reussir_syntax::kind::TokenKey;
use serde::{Deserialize, Serialize};

use crate::ir_binary;
use crate::ir_table::{NameId, PathId, TyId};
use crate::semi::const_eval::{ConstScalar, ConstValue as Value};
use crate::semi::ty::{
    DefId, Flexivity, FpTy, GenericId, HoleId, IntTy, Ty as InternedTy, TyCtxt, TyKind,
};

/// Each type refers only to earlier entries in the table.
/// The binary format uses the order of the variants. Only HIR uses the last two.
#[derive(Clone, Debug, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub enum Ty<Param, TraitPath> {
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
    /// A trait method lists the type parameters of the trait before its own.
    Generic(Param),
    /// The first argument of the trait is the type that implements it.
    Assoc {
        path: TraitPath,
        args: Vec<TyId>,
        name: NameId,
    },
}

/// The capability prefix of a record type.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub enum Cap {
    None,
    Flex,
    Rigid,
    Regional,
}

/// A sequence names its element type. A record names its path.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub enum ConstValue {
    Scalar(ConstScalar),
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

/// Each builder resolves type references in its own table and scope.
pub(crate) trait Build<'tcx> {
    type Param: Copy;
    type TraitPath: Copy;

    fn tcx(&self) -> &TyCtxt<'tcx>;
    fn ty(&mut self, id: TyId) -> InternedTy<'tcx>;
    fn lookup_record(&mut self, path: PathId) -> Option<DefId>;
    fn param_ty(&mut self, position: Self::Param) -> InternedTy<'tcx>;
    fn assoc_ty(&mut self, path: Self::TraitPath, args: &[TyId], name: NameId) -> InternedTy<'tcx>;

    fn const_value(&mut self, value: &ConstValue) -> Value<'tcx> {
        match value {
            ConstValue::Scalar(scalar) => Value::Scalar(scalar.clone()),
            ConstValue::Seq { elem, elems } => Value::Seq {
                elem: self.ty(*elem),
                elems: elems.iter().map(|e| self.const_value(e)).collect(),
            },
            ConstValue::Record {
                path,
                variant,
                fields,
            } => match self.lookup_record(*path) {
                Some(def) => Value::Record {
                    def,
                    variant: *variant,
                    fields: fields.iter().map(|f| self.const_value(f)).collect(),
                },
                None => Value::Seq {
                    elem: self.tcx().mk_unit(),
                    elems: Vec::new(),
                },
            },
        }
    }

    /// Make one entry of the type table.
    fn table_ty(&mut self, t: &Ty<Self::Param, Self::TraitPath>) -> InternedTy<'tcx> {
        match t {
            Ty::Signed(w) => self.tcx().mk_int(IntTy::Signed(*w)),
            Ty::Unsigned(w) => self.tcx().mk_int(IntTy::Unsigned(*w)),
            Ty::Ieee(w) => self.tcx().mk_fp(FpTy::Ieee(*w)),
            Ty::BFloat16 => self.tcx().mk_fp(FpTy::BFloat16),
            Ty::Bool => self.tcx().mk_bool(),
            Ty::Str => self.tcx().mk_str(),
            Ty::Char => self.tcx().mk_char(),
            Ty::Unit => self.tcx().mk_unit(),
            Ty::Tuple(fields) => {
                let fields = self.tys(fields);
                self.tcx().mk_tuple(&fields)
            }
            Ty::Bottom => self.tcx().mk(TyKind::Bottom),
            Ty::Generic(position) => self.param_ty(*position),
            Ty::Assoc { path, args, name } => self.assoc_ty(*path, args, *name),
            Ty::Nullable(inner) => {
                let inner = self.ty(*inner);
                self.tcx().mk_nullable(inner)
            }
            Ty::ConstSeq(elem) => {
                let elem = self.ty(*elem);
                self.tcx().mk_const_seq(elem)
            }
            Ty::BigInt(b) => self.tcx().mk(TyKind::BigInt(*b)),
            Ty::Cell { inner, kind } => {
                let inner = self.ty(*inner);
                self.tcx().mk_cell(inner, *kind)
            }
            Ty::Arc(inner) => {
                let inner = self.ty(*inner);
                self.tcx().mk_arc(inner)
            }
            Ty::Record { cap, path, args } => {
                let Some(def) = self.lookup_record(*path) else {
                    return self.tcx().mk_unit();
                };
                let args = self.tys(args);
                self.tcx().mk_record(def, &args, flexivity(*cap))
            }
            Ty::Closure { params, ret } => {
                let params = self.tys(params);
                let ret = self.ty(*ret);
                self.tcx().mk_closure(&params, ret)
            }
            Ty::Array { elem, dims } => {
                let elem = self.ty(*elem);
                self.tcx().mk_array(elem, dims)
            }
            Ty::DefaultPlacement => self.tcx().mk(TyKind::DefaultPlacement),
            Ty::GenericAddrSpace => self.tcx().mk(TyKind::GenericAddrSpace),
            Ty::Simd {
                elem,
                dims,
                scalable,
            } => {
                let elem = self.ty(*elem);
                self.tcx().mk_simd(elem, dims, *scalable)
            }
            Ty::Ptr { space, kind } => {
                let space = self.ty(*space);
                self.tcx().mk_ptr(space, *kind)
            }
            Ty::DevArray {
                elem,
                dims,
                placement,
            } => {
                let elem = self.ty(*elem);
                let placement = placement.map(|p| self.ty(p));
                self.tcx().mk_devarray(elem, dims, placement)
            }
            Ty::Token => self.tcx().mk(TyKind::Token),
            Ty::Future(payloads) => {
                let payloads = self.tys(payloads);
                self.tcx().mk_future(&payloads)
            }
            Ty::Tensor { elem, dims } => {
                let elem = self.ty(*elem);
                self.tcx().mk_tensor(elem, dims)
            }
        }
    }

    fn tys(&mut self, ids: &[TyId]) -> Vec<InternedTy<'tcx>> {
        ids.iter().map(|&id| self.ty(id)).collect()
    }
}

fn flexivity(c: Cap) -> Flexivity {
    match c {
        Cap::None => Flexivity::Irrelevant,
        Cap::Flex => Flexivity::Flex,
        Cap::Rigid => Flexivity::Rigid,
        Cap::Regional => Flexivity::Regional,
    }
}

/// Each printer supplies paths and the syntax for types before monomorphization.
pub(crate) trait Print {
    fn path(&self, def: DefId) -> String;
    fn generic(&self, id: GenericId) -> String;
    fn assoc(&self, def: DefId, name: TokenKey, args: &[InternedTy<'_>]) -> Doc<'static>;
    fn hole(&self, id: HoleId) -> Doc<'static>;

    fn simd_extents(&self, dims: &[u64], scalable: bool) -> String {
        crate::semi::ty::simd_extents_text(dims, scalable)
    }

    fn shape(&self, elem: InternedTy<'_>, dims: &[u64]) -> Doc<'static> {
        let mut d = text("[") + self.ty(elem) + text(";");
        for (i, &extent) in dims.iter().enumerate() {
            let sep = if i > 0 { "," } else { "" };
            if extent == crate::semi::ty::DYNAMIC_EXTENT {
                d = d + text(format!("{sep} ?"));
            } else {
                d = d + text(format!("{sep} {extent}"));
            }
        }
        d + text("]")
    }

    fn ty(&self, ty: InternedTy<'_>) -> Doc<'static> {
        match *ty.kind() {
            TyKind::Int(IntTy::Signed(w)) => text(format!("i{w}")),
            TyKind::Int(IntTy::Unsigned(w)) => text(format!("u{w}")),
            TyKind::BigInt(b) => text(b.name()),
            TyKind::Fp(FpTy::Ieee(w)) => text(format!("f{w}")),
            TyKind::Fp(FpTy::BFloat16) => text("bf16"),
            TyKind::Bool => text("bool"),
            TyKind::Str => text("str"),
            TyKind::Char => text("char"),
            TyKind::Unit => text("()"),
            TyKind::Tuple(fields) => {
                text("(")
                    + comma_sep(fields.iter().map(|&f| self.ty(f)).collect())
                    + text(if fields.len() == 1 { ",)" } else { ")" })
            }
            TyKind::Bottom => text("!"),
            TyKind::Generic(g) => text(self.generic(g)),
            TyKind::Assoc {
                trait_def,
                name,
                args,
            } => self.assoc(trait_def, name, args),
            TyKind::Hole(id) => self.hole(id),
            TyKind::Nullable(inner) => text("Nullable<") + self.ty(inner) + text(">"),
            TyKind::ConstSeq(elem) => text("ConstSeq<") + self.ty(elem) + text(">"),
            TyKind::Cell { elem, kind } => {
                text(kind.surface_name()) + text("<") + self.ty(elem) + text(">")
            }
            TyKind::Arc(inner) => text("Arc<") + self.ty(inner) + text(">"),
            TyKind::Array { elem, dims } => self.shape(elem, dims),
            TyKind::DefaultPlacement => text("DefaultPlacement"),
            TyKind::GenericAddrSpace => text("GenericAddrSpace"),
            TyKind::Simd {
                elem,
                dims,
                scalable,
            } => {
                let extents = self.simd_extents(dims, scalable);
                text("Simd<[") + self.ty(elem) + text(format!("; {extents}]>"))
            }
            TyKind::Ptr { space, kind } => {
                text(kind.surface_name()) + text("<") + self.ty(space) + text(">")
            }
            TyKind::DevArray {
                elem,
                dims,
                placement,
            } => {
                let inner = if dims.is_empty() {
                    self.ty(elem)
                } else {
                    self.shape(elem, dims)
                };
                text("DevArray<")
                    + inner
                    + if matches!(placement.kind(), TyKind::DefaultPlacement) {
                        Doc::Null
                    } else {
                        text(", ") + self.ty(placement)
                    }
                    + text(">")
            }
            TyKind::Token => text("Token"),
            TyKind::Future(payloads) => {
                text("Future<")
                    + comma_sep(payloads.iter().map(|&p| self.ty(p)).collect())
                    + text(">")
            }
            TyKind::Tensor { elem, dims } => {
                let inner = if dims.is_empty() {
                    self.ty(elem)
                } else {
                    self.shape(elem, dims)
                };
                text("Tensor<") + inner + text(">")
            }
            TyKind::Record { def, args, flex } => {
                let prefix = match flex {
                    Flexivity::Flex => text("[flex] "),
                    Flexivity::Rigid => text("[rigid] "),
                    Flexivity::Regional => text("[regional] "),
                    Flexivity::Irrelevant => Doc::Null,
                };
                prefix + text(format!("#{}", self.path(def))) + self.ty_args(args)
            }
            TyKind::Closure { params, ret } => {
                let parts: Vec<Doc<'static>> = params.iter().map(|&p| self.ty(p)).collect();
                text("(") + comma_sep(parts) + text(") -> ") + self.ty(ret)
            }
        }
    }

    /// Optional `::<args>` type-argument list.
    fn ty_args(&self, args: &[InternedTy<'_>]) -> Doc<'static> {
        if args.is_empty() {
            Doc::Null
        } else {
            let parts: Vec<Doc<'static>> = args.iter().map(|&a| self.ty(a)).collect();
            text("::<") + comma_sep(parts) + text(">")
        }
    }

    fn const_value(&self, value: &Value<'_>) -> Doc<'static> {
        match value {
            Value::Scalar(scalar) => text(const_scalar_lit(scalar)),
            Value::Seq { elem, elems } => {
                self.const_seq(elems) + text(" : ConstSeq<") + self.ty(*elem) + text(">")
            }
            Value::Record {
                def,
                variant,
                fields,
            } => {
                let fields = comma_sep(fields.iter().map(|f| self.const_value(f)).collect());
                let head = text(format!("#{}", self.path(*def)));
                match variant {
                    None => head + text("{") + fields + text("}"),
                    Some(v) => head + text(format!("#{v}(")) + fields + text(")"),
                }
            }
        }
    }

    fn const_seq(&self, elems: &[Value<'_>]) -> Doc<'static> {
        let elems = elems.iter().map(|e| self.const_value(e)).collect();
        text("ConstSeq[") + comma_sep(elems) + text("]")
    }
}

/// A scalar constant in the expression syntax's literal form.
fn const_scalar_lit(scalar: &ConstScalar) -> String {
    match scalar {
        ConstScalar::Int(n) => n.to_string(),
        ConstScalar::Float(f) => f.to_string(),
        ConstScalar::Bool(b) => b.to_string(),
        ConstScalar::Char(c) => format!("char#{c}"),
    }
}

pub(crate) fn text(s: impl Into<String>) -> Doc<'static> {
    Doc::from(s.into())
}

pub(crate) fn comma_sep(docs: Vec<Doc<'static>>) -> Doc<'static> {
    sep_by(docs, ", ")
}

pub(crate) fn sep_by(docs: Vec<Doc<'static>>, sep: &'static str) -> Doc<'static> {
    let mut d = Doc::Null;
    for (i, item) in docs.into_iter().enumerate() {
        if i > 0 {
            d = d + text(sep);
        }
        d = d + item;
    }
    d
}

#[cfg(test)]
mod tests {
    use crate::full::mir::raw::Ty as MirTy;
    use crate::ir_binary::{from_bytes, to_bytes};
    use crate::ir_table::{NameId, PathId, TyId};
    use crate::semi::hir::raw::Ty as HirTy;

    #[test]
    fn constants_round_trip_between_hir_and_mir() {
        use crate::full::mir::raw::ConstValue as MirValue;
        use crate::semi::const_eval::ConstScalar;
        use crate::semi::hir::raw::ConstValue as HirValue;

        let value = HirValue::Seq {
            elem: TyId(1),
            elems: vec![HirValue::Record {
                path: PathId(0),
                variant: Some(2),
                fields: vec![HirValue::Scalar(ConstScalar::Bool(true))],
            }],
        };
        let bytes = to_bytes(&value);
        let decoded = from_bytes::<MirValue>(&bytes).unwrap();
        assert_eq!(to_bytes(&decoded), bytes);
    }

    #[test]
    fn only_hir_reads_type_parameters_and_associated_types() {
        let types = [
            HirTy::Generic(0),
            HirTy::Assoc {
                path: PathId(2),
                args: vec![TyId(0)],
                name: NameId(1),
            },
        ];
        for ty in types {
            let bytes = to_bytes(&ty);
            assert_eq!(from_bytes::<HirTy>(&bytes).unwrap(), ty);
            assert!(from_bytes::<MirTy>(&bytes).is_err());
        }
    }
}
