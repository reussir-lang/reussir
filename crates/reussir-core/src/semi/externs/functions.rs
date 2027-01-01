//! The bodies of the functions of the loaded packages.

use super::items::ExternItems;
use crate::semi::ctxt::{FfiImport, FuncProto};
use crate::semi::hir::interface::ItemRef;
use crate::semi::hir::raw::{Func, FuncBody};
use crate::semi::hir::{Function, VarId};
use crate::semi::ty::DefId;

/// A function of a different package, with its body if the interface has one.
pub struct ExternFunction<'tcx> {
    pub function: Function<'tcx>,
    /// The foreign text of an `#[ffi(import)]` function.
    pub ffi_import: Option<FfiImport>,
}

impl<'tcx> ExternItems<'_, 'tcx> {
    /// The function, or `None` if no loaded package has it.
    pub fn function(&self, def: DefId) -> Result<Option<&ExternFunction<'tcx>>, String> {
        if !def.is_extern() {
            return Ok(None);
        }
        if let Some(function) = self.functions.get(&def) {
            return function.as_ref().map(Some).map_err(String::clone);
        }
        let ItemRef::Function(raw) = self.defs.item(def) else {
            return Ok(None);
        };
        let Some(proto) = self.proto(def) else {
            return Ok(None);
        };
        let function = self.make_function(raw, proto);
        let function = function.map_err(|error| self.cannot_read(def, &error));
        let function = self.functions.insert(def, Box::new(function));
        function.as_ref().map(Some).map_err(String::clone)
    }

    fn make_function(
        &self,
        raw: &Func,
        proto: &FuncProto<'tcx>,
    ) -> Result<ExternFunction<'tcx>, String> {
        let package = self.defs.package(proto.def);
        let interface = self.defs.packages[package].interface;
        let body = raw.body.map(|body| interface.take_body(body)).transpose()?;
        let mut ffi_import = None;
        let body = match &body {
            Some(FuncBody::Expr(body)) => {
                let generics = proto.generics.iter().map(|&(_, generic)| generic);
                Some(self.build(package, |b| b.body(generics, body))?)
            }
            Some(FuncBody::Ffi(body)) => {
                ffi_import = Some(FfiImport {
                    body: body.clone(),
                    span: proto.span,
                    file: proto.file,
                });
                None
            }
            None => None,
        };
        let params = proto.params.iter().zip(&raw.params);
        let params = params.map(|(&(name, ty), raw)| (name, VarId(raw.var), ty));
        let function = Function {
            def: proto.def,
            name: proto.name,
            visibility: proto.visibility,
            generics: proto.generics.clone(),
            regional_generics: proto.regional_generics.clone(),
            params: params.collect(),
            return_ty: proto.return_ty,
            is_regional: proto.is_regional,
            is_kernel: proto.is_kernel,
            inline: proto.inline,
            cold: proto.cold,
            body,
            span: proto.span,
            file: proto.file,
        };
        Ok(ExternFunction {
            function,
            ffi_import,
        })
    }
}
