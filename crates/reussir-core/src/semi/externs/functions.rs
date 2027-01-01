//! The functions of the loaded packages.
//!
//! The declaration pass gives the signature of each function. A binary
//! interface then gives the body of a function at its first use, and a text
//! interface gives all bodies when it loads.

use std::cell::{OnceCell, RefCell};

use reussir_syntax::SessionInterner;
use rustc_hash::FxHashMap;

use crate::semi::ctxt::{FfiImport, FuncProto};
use crate::semi::hir::Function;
use crate::semi::hir::build::{Made, SessionSpace, build_body};
use crate::semi::hir::interface::Functions;
use crate::semi::hir::raw::FuncBody;
use crate::semi::resolve::DefTable;
use crate::semi::ty::{DefId, TyCtxt};

/// A function of a different package, with its body if the interface has one.
pub struct ExternFunction<'tcx> {
    pub function: Function<'tcx>,
    /// The foreign text of an `#[ffi(import)]` function.
    pub ffi_import: Option<FfiImport>,
}

/// The functions that the session made from the interfaces.
pub struct ExternBodies<'a, 'tcx> {
    interner: &'a SessionInterner,
    packages: Vec<Package<'a, 'tcx>>,
    functions: FxHashMap<DefId, Entry<'tcx>>,
}

struct Package<'a, 'tcx> {
    source: &'a Functions<'a>,
    /// `None` before the first body.
    made: RefCell<Option<Made<'tcx>>>,
}

struct Entry<'tcx> {
    package: usize,
    /// The position of the function in its interface.
    row: usize,
    function: OnceCell<Result<Box<ExternFunction<'tcx>>, String>>,
}

impl<'a, 'tcx> ExternBodies<'a, 'tcx> {
    pub(in crate::semi) fn new(interner: &'a SessionInterner) -> Self {
        Self {
            interner,
            packages: Vec::new(),
            functions: FxHashMap::default(),
        }
    }

    /// Add the functions of a package, in the order of its interface.
    pub(super) fn add_package(
        &mut self,
        source: &'a Functions<'a>,
        defs: impl IntoIterator<Item = DefId>,
    ) {
        let package = self.packages.len();
        self.packages.push(Package {
            source,
            made: RefCell::new(None),
        });
        self.functions
            .extend(defs.into_iter().enumerate().map(|(row, def)| {
                let function = OnceCell::new();
                let entry = Entry {
                    package,
                    row,
                    function,
                };
                (def, entry)
            }));
    }
}

/// [`ExternBodies`] with the tables of the session to which a body refers.
#[derive(Clone, Copy)]
pub struct ExternFunctions<'a, 'tcx> {
    pub bodies: &'a ExternBodies<'a, 'tcx>,
    pub tcx: &'a TyCtxt<'tcx>,
    pub defs: &'a DefTable,
    pub protos: &'a FxHashMap<DefId, FuncProto<'tcx>>,
}

impl<'a, 'tcx> ExternFunctions<'a, 'tcx> {
    pub fn contains(self, def: DefId) -> bool {
        self.bodies.functions.contains_key(&def)
    }

    /// The signatures of all functions, in no specified order.
    pub fn signatures(self) -> impl Iterator<Item = &'a FuncProto<'tcx>> {
        self.bodies
            .functions
            .keys()
            .map(move |def| &self.protos[def])
    }

    /// The functions, in the order of their defs.
    #[cfg(test)]
    pub fn all(self) -> Vec<&'a Function<'tcx>> {
        let mut functions: Vec<_> = self
            .bodies
            .functions
            .keys()
            .map(|&def| &self.get(def).unwrap().unwrap().function)
            .collect();
        functions.sort_by_key(|function| function.def.0);
        functions
    }

    /// The function, or `None` if no loaded package has it.
    pub fn get(self, def: DefId) -> Result<Option<&'a ExternFunction<'tcx>>, String> {
        let Some(entry) = self.bodies.functions.get(&def) else {
            return Ok(None);
        };
        let function = entry.function.get_or_init(|| {
            let function = self.make(entry, &self.protos[&def]);
            function.map(Box::new).map_err(|error| {
                let path = self.defs.path(def).display(&**self.bodies.interner);
                format!("cannot read `{path}` from the interface of its package: {error}")
            })
        });
        function.as_deref().map(Some).map_err(String::clone)
    }

    fn make(
        self,
        entry: &Entry<'tcx>,
        proto: &FuncProto<'tcx>,
    ) -> Result<ExternFunction<'tcx>, String> {
        let package = &self.bodies.packages[entry.package];
        let (vars, body) = package.source.take(entry.row)?;
        let mut ffi_import = None;
        let body = match &body {
            Some(FuncBody::Expr(body)) => {
                let tables = &package.source.tables;
                let mut slot = package.made.borrow_mut();
                let made = slot.get_or_insert_with(|| Made::new(tables));
                let session = SessionSpace {
                    interner: self.bodies.interner,
                    defs: self.defs,
                };
                let generics = proto.generics.iter().map(|&(_, generic)| generic);
                let body = build_body(self.tcx, session, tables, made, generics, body);
                if body.is_err() {
                    // The tables have an entry for each item that is missing.
                    *slot = None;
                }
                Some(body?)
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
        let params = proto.params.iter().zip(vars);
        let function = Function {
            def: proto.def,
            name: proto.name,
            visibility: proto.visibility,
            generics: proto.generics.clone(),
            regional_generics: proto.regional_generics.clone(),
            params: params.map(|(&(name, ty), var)| (name, var, ty)).collect(),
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
