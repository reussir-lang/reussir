//! The items that a session made from the loaded interfaces.
//!
//! The session makes an item at its first request. The numbers of the ids are in
//! the order of the requests, so an output must not depend on them.

use std::cell::{OnceCell, RefCell};
use std::rc::Rc;

use elsa::{FrozenMap, FrozenVec};
use reussir_syntax::kind::TokenKey;
use reussir_syntax::source::FileId;
use rustc_hash::{FxBuildHasher, FxHashMap, FxHashSet};
use smallvec::SmallVec;

use super::defs::ExternDefs;
use super::functions::ExternFunction;
use crate::feature::FeatureSet;
use crate::ir_table::Entries;
use crate::semi::ctxt::{FfiPrelude, FuncProto, GenericInfo, Record};
use crate::semi::hir::TraitNames;
use crate::semi::hir::build::{Builder, Made, Space};
use crate::semi::hir::interface::{ItemRef, Loaded};
use crate::semi::hir::raw::ImplItem;
use crate::semi::resolve::DefKind;
use crate::semi::traits::coherence::{HeadKey, head_key, unify_args, vector_impls_overlap};
use crate::semi::traits::{ImplDef, ImplId, TraitDef, TraitId};
use crate::semi::ty::{DefId, GenericId, TyCtxt};

pub struct ExternItems<'a, 'tcx> {
    pub(super) tcx: &'a TyCtxt<'tcx>,
    pub(super) defs: Rc<ExternDefs<'a>>,
    /// The traits of the compiler by name. See [`Self::set_builtin_traits`].
    builtin_traits: OnceCell<FxHashMap<TokenKey, BuiltinTrait>>,
    /// For each package what the builder made from its tables. `None` before the
    /// first item.
    made: Vec<RefCell<Option<Made<'tcx>>>>,
    generics: FrozenVec<Box<GenericInfo>>,
    records: ByDef<Record<'tcx>>,
    protos: ByDef<FuncProto<'tcx>>,
    /// An error stays here, because the body of a function is available one time.
    pub(super) functions: ByDef<Result<ExternFunction<'tcx>, String>>,
    traits: ByDef<TraitDef<'tcx>>,
    impls: FrozenVec<Box<ImplDef<'tcx>>>,
    /// The impls of a trait for a record, or for all types that are not records.
    impl_lists: FrozenMap<(TraitId, Option<DefId>), Box<[ExternImpl]>, FxBuildHasher>,
}

type ByDef<T> = FrozenMap<DefId, Box<T>, FxBuildHasher>;

/// A trait that the compiler declares outside of all packages.
pub(in crate::semi) struct BuiltinTrait {
    pub def: DefId,
    pub id: TraitId,
    /// The trait that a bound with this name refers to: the declaration in `core`
    /// if there is one.
    pub bound: TraitId,
}

pub(in crate::semi) struct ExternImpl {
    pub head: HeadKey,
    pub id: ImplId,
    /// The package and the row in its interface.
    position: (usize, usize),
}

/// A trait has the same position in the two id spaces.
fn trait_id(def: DefId) -> TraitId {
    TraitId::from_extern(def.extern_index())
}

fn trait_def(id: TraitId) -> DefId {
    DefId::from_extern(id.extern_index())
}

impl<'a, 'tcx> ExternItems<'a, 'tcx> {
    pub(super) fn new(tcx: &'a TyCtxt<'tcx>, defs: Rc<ExternDefs<'a>>) -> Self {
        Self {
            tcx,
            builtin_traits: OnceCell::new(),
            made: defs.packages.iter().map(|_| RefCell::new(None)).collect(),
            defs,
            generics: FrozenVec::new(),
            records: FrozenMap::default(),
            protos: FrozenMap::default(),
            functions: FrozenMap::default(),
            traits: FrozenMap::default(),
            impls: FrozenVec::new(),
            impl_lists: FrozenMap::default(),
        }
    }

    /// Set the traits of the compiler. This must be before the first item: the
    /// declarations of the language items in the interfaces decide the bounds.
    pub(super) fn set_builtin_traits(
        &self,
        traits: impl Iterator<Item = (TokenKey, BuiltinTrait)>,
    ) {
        self.builtin_traits.get_or_init(|| traits.collect());
    }

    fn builtin_traits(&self) -> &FxHashMap<TokenKey, BuiltinTrait> {
        self.builtin_traits
            .get()
            .expect("set before the first item")
    }

    pub fn record(&self, def: DefId) -> Option<&Record<'tcx>> {
        if let Some(record) = self.records.get(&def) {
            return Some(record);
        }
        let ItemRef::Record(raw) = self.defs.item(def) else {
            return None;
        };
        let record = self.make_item(def, |b| b.record(raw));
        Some(self.records.insert(def, Box::new(record)))
    }

    /// The signature of a function.
    pub fn proto(&self, def: DefId) -> Option<&FuncProto<'tcx>> {
        if let Some(proto) = self.protos.get(&def) {
            return Some(proto);
        }
        let ItemRef::Function(raw) = self.defs.item(def) else {
            return None;
        };
        let function = self.make_item(def, |b| b.func(raw, None));
        let params = function.params.into_iter();
        let proto = FuncProto {
            def,
            name: function.name,
            visibility: function.visibility,
            generics: function.generics,
            regional_generics: function.regional_generics,
            params: params.map(|(name, _, ty)| (name, ty)).collect(),
            return_ty: function.return_ty,
            impl_module: None,
            self_ty: None,
            self_assoc_tys: Vec::new(),
            is_regional: function.is_regional,
            is_kernel: function.is_kernel,
            inline: function.inline,
            cold: function.cold,
            span: function.span,
            file: function.file,
        };
        Some(self.protos.insert(def, Box::new(proto)))
    }

    /// The optional features that a function needs.
    pub fn requirements(&self, def: DefId) -> FeatureSet {
        let ItemRef::Function(raw) = self.defs.item(def) else {
            return FeatureSet::EMPTY;
        };
        raw.requirements().unwrap_or_else(|error| {
            self.defs.report(self.cannot_read(def, &error));
            FeatureSet::EMPTY
        })
    }

    pub fn trait_by_def(&self, def: DefId) -> Option<TraitId> {
        let is_trait = self.defs.info(def).kind == DefKind::Trait;
        is_trait.then_some(trait_id(def))
    }

    pub fn trait_def(&self, id: TraitId) -> &TraitDef<'tcx> {
        let def = trait_def(id);
        if let Some(def) = self.traits.get(&def) {
            return def;
        }
        let ItemRef::Trait(raw) = self.defs.item(def) else {
            unreachable!("only a trait has a `TraitId`");
        };
        let text = self.make_item(def, |b| b.trait_text(raw));
        let mut names = SessionNames::new(self, self.defs.package(def));
        let made = text.to_def(id, &mut names);
        if let Some(error) = names.error {
            self.defs.report(self.cannot_read(def, &error));
        }
        self.traits.insert(def, Box::new(made))
    }

    pub fn impl_def(&self, id: ImplId) -> &ImplDef<'tcx> {
        &self.impls[id.extern_index()]
    }

    /// The name and the bounds of a type parameter.
    pub fn generic(&self, id: GenericId) -> Option<&GenericInfo> {
        self.generics.get(id.extern_index())
    }

    /// The type parameters of the items that the session made.
    pub fn generics(&self) -> impl Iterator<Item = (GenericId, &GenericInfo)> {
        let infos = self.generics.iter().enumerate();
        infos.map(|(index, info)| (GenericId::from_extern(index), info))
    }

    /// The traits that have a method or a constant with this name, in the order of
    /// the interfaces.
    pub fn traits_with_member(&self, name: TokenKey) -> impl Iterator<Item = TraitId> {
        let traits = self.defs.traits_with_member(name).iter();
        let traits =
            traits.filter_map(|&(package, row)| self.defs.at(package, DefKind::Trait, row));
        traits.map(trait_id)
    }

    /// A key for a sort of traits that does not depend on the order of the
    /// requests.
    pub fn trait_position(&self, id: TraitId) -> (usize, usize) {
        self.defs.position(trait_def(id))
    }

    /// The impls of a trait for the types with this head. The orphan rule permits
    /// an impl only in the package of the trait or of the record.
    pub(in crate::semi) fn impls_for(
        &self,
        trait_id: TraitId,
        head: HeadKey,
    ) -> impl Iterator<Item = ImplId> {
        let record = match head {
            HeadKey::Record(def) => Some(def),
            _ => None,
        };
        let impls = self.impl_list(trait_id, record).iter();
        impls.filter(move |imp| imp.head == head).map(|imp| imp.id)
    }

    fn impl_list(&self, trait_id: TraitId, record: Option<DefId>) -> &[ExternImpl] {
        // No other package can name a record of this package.
        if record.is_some_and(|def| !def.is_extern()) {
            return &[];
        }
        let key = (trait_id, record);
        if let Some(impls) = self.impl_lists.get(&key) {
            return impls;
        }
        let impls = self.make_impls(trait_id, record);
        self.impl_lists.insert(key, impls.into())
    }

    fn make_impls(&self, trait_id: TraitId, record: Option<DefId>) -> Vec<ExternImpl> {
        let trait_ = trait_id.is_extern().then(|| trait_def(trait_id));
        let trait_path = match trait_ {
            Some(def) => self.defs.path_text(def),
            None => {
                let mut builtin = self.builtin_traits().iter();
                let Some((&name, _)) = builtin.find(|(_, builtin)| builtin.id == trait_id) else {
                    return Vec::new();
                };
                self.defs.resolver().resolve(name).to_owned()
            }
        };
        let record_path = record.map(|def| self.defs.path_text(def));
        let items = [trait_, record].into_iter().flatten();
        let mut packages: SmallVec<[usize; 2]> = items.map(|def| self.defs.package(def)).collect();
        packages.sort_unstable();
        packages.dedup();

        let mut impls: Vec<ExternImpl> = Vec::new();
        for package in packages {
            let name = self.defs.packages[package].name;
            let interface = self.defs.packages[package].interface;
            let found = interface.find_impls(&trait_path, record_path.as_deref().unwrap_or(""));
            let mut add = |row, raw: &ImplItem| -> Result<(), String> {
                let imp = self.make_impl(package, trait_id, raw)?;
                let head = head_key(imp.self_ty).ok_or("the self type is a type parameter")?;
                let same_head = impls.iter().filter(|other| other.head == head);
                if let Some(other) = same_head
                    .into_iter()
                    .find(|other| overlap(self.impl_def(other.id), &imp))
                {
                    let other = self.defs.packages[other.position.0].name;
                    return Err(format!("it overlaps an impl of package `{other}`"));
                }
                let id = imp.id;
                let position = (package, row);
                self.impls.push(Box::new(imp));
                impls.push(ExternImpl { head, id, position });
                Ok(())
            };
            let added =
                found.and_then(|found| (found.iter()).try_for_each(|(row, raw)| add(*row, raw)));
            if let Err(error) = added {
                self.defs.report(format!(
                    "cannot read an impl of `{trait_path}` from the interface of `{name}`: {error}"
                ));
            }
        }
        impls
    }

    fn make_impl(
        &self,
        package: usize,
        trait_id: TraitId,
        raw: &ImplItem,
    ) -> Result<ImplDef<'tcx>, String> {
        let text = self.build(package, |b| b.impl_text(raw))?;
        // The traits of the compiler have no members.
        let trait_def = trait_id.is_extern().then(|| self.trait_def(trait_id));
        let id = ImplId::from_extern(self.impls.len());
        let mut names = SessionNames::new(self, package);
        let imp = text.to_def(self.tcx, id, trait_id, trait_def, &mut names)?;
        names.error.map_or(Ok(imp), Err)
    }

    /// The traits of all packages, in the order of the interfaces.
    pub fn all_traits(&self) -> impl Iterator<Item = TraitId> {
        let packages = self.defs.packages.iter().enumerate();
        let rows = packages.flat_map(|(package, ext)| {
            let rows = 0..ext.interface.count(DefKind::Trait);
            rows.map(move |row| (package, row))
        });
        let defs = rows.filter_map(|(package, row)| self.defs.at(package, DefKind::Trait, row));
        defs.map(trait_id)
    }

    /// The impls of all packages, in the order of the interfaces.
    pub fn all_impls(&self) -> impl Iterator<Item = ImplId> {
        (0..self.defs.packages.len()).flat_map(|package| self.impls_of(package))
    }

    fn impls_of(&self, package: usize) -> Vec<ImplId> {
        let interface = self.defs.packages[package].interface;
        let mut impls = Vec::new();
        for (row, head) in interface.impl_heads().enumerate() {
            let list = head.and_then(|(trait_path, record)| {
                let mut names = SessionNames::new(self, package);
                let trait_path = interface.path(trait_path)?;
                let record = record.map(|record| interface.path(record)).transpose()?;
                let trait_id = names.trait_id(&trait_path);
                let record = record.map(|record| names.item(DefKind::Record, &record));
                match (trait_id, names.error) {
                    (Some(trait_id), None) => Ok(self.impl_list(trait_id, record.flatten())),
                    (_, error) => Err(error.unwrap_or_default()),
                }
            });
            match list {
                Ok(list) => {
                    let mut list = list.iter();
                    impls.extend(
                        list.find(|imp| imp.position == (package, row))
                            .map(|i| i.id),
                    );
                }
                Err(error) => {
                    let name = self.defs.packages[package].name;
                    let error =
                        format!("cannot read an impl from the interface of `{name}`: {error}");
                    self.defs.report(error);
                }
            }
        }
        impls
    }

    /// The foreign source blocks of a package.
    pub(super) fn ffi_preludes(&self, package: usize) -> Vec<FfiPrelude> {
        let preludes = self.defs.packages[package].interface.ffi_preludes();
        let (preludes, error) = self.make(package, |b| {
            let preludes = preludes.iter().map(|prelude| b.ffi_prelude(prelude));
            preludes.collect()
        });
        if let Some(error) = error {
            self.defs.report(self.defs.cannot_read(package, &error));
        }
        preludes
    }

    /// Make all items of a package and report their errors.
    pub(super) fn make_all(&self, package: usize) {
        let interface = self.defs.packages[package].interface;
        for kind in [DefKind::Trait, DefKind::Record, DefKind::Function] {
            let rows = 0..interface.count(kind);
            for def in rows.filter_map(|row| self.defs.at(package, kind, row)) {
                match kind {
                    DefKind::Trait => {
                        self.trait_def(trait_id(def));
                    }
                    DefKind::Record => {
                        self.record(def);
                    }
                    DefKind::Function => {
                        if let Err(error) = self.function(def) {
                            self.defs.report(error);
                        }
                    }
                }
            }
        }
        self.impls_of(package);
    }

    /// Call `make` with a builder for the items of a package. The second part of
    /// the result is the first error.
    fn make<T>(
        &self,
        package: usize,
        make: impl FnOnce(&mut Builder<'_, 'tcx, SessionSpace<'_, 'a, 'tcx>>) -> T,
    ) -> (T, Option<String>) {
        let interface = self.defs.packages[package].interface;
        let files = interface.files().len();
        let space = SessionSpace(SessionNames::new(self, package));
        let mut slot = self.made[package].borrow_mut();
        let made = slot.get_or_insert_with(|| Made::new(interface));
        let mut builder = Builder::new(self.tcx, interface, files, made, space);
        let result = make(&mut builder);
        let error = builder.error.take();
        if error.is_some() {
            // The tables have entries that are not complete.
            *slot = None;
        }
        (result, error)
    }

    pub(super) fn build<T>(
        &self,
        package: usize,
        make: impl FnOnce(&mut Builder<'_, 'tcx, SessionSpace<'_, 'a, 'tcx>>) -> T,
    ) -> Result<T, String> {
        let (result, error) = self.make(package, make);
        error.map_or(Ok(result), Err)
    }

    /// As [`Self::build`], for the definition of `def`. Reports an error, and gives
    /// the parts without it.
    fn make_item<T>(
        &self,
        def: DefId,
        make: impl FnOnce(&mut Builder<'_, 'tcx, SessionSpace<'_, 'a, 'tcx>>) -> T,
    ) -> T {
        let (item, error) = self.make(self.defs.package(def), make);
        if let Some(error) = error {
            self.defs.report(self.cannot_read(def, &error));
        }
        item
    }

    pub(super) fn cannot_read(&self, def: DefId, error: &str) -> String {
        let path = self.defs.path_text(def);
        format!("cannot read `{path}` from the interface of its package: {error}")
    }

    /// Get the errors since the last call.
    pub fn take_errors(&self) -> Vec<String> {
        self.defs.take_errors()
    }
}

/// Whether two impls of one trait with the same head apply to one type.
fn overlap<'tcx>(a: &ImplDef<'tcx>, b: &ImplDef<'tcx>) -> bool {
    vector_impls_overlap(a.self_ty, b.self_ty).unwrap_or_else(|| {
        let vars: FxHashSet<GenericId> = a.generics.iter().chain(&b.generics).copied().collect();
        let mut subst = FxHashMap::default();
        unify_args(&a.trait_ref.args, &b.trait_ref.args, &vars, &mut subst)
    })
}

/// The names in the interface of a package.
struct SessionNames<'s, 'a, 'tcx> {
    items: &'s ExternItems<'a, 'tcx>,
    package: usize,
    /// The first name that has no item.
    error: Option<String>,
}

impl<'s, 'a, 'tcx> SessionNames<'s, 'a, 'tcx> {
    fn new(items: &'s ExternItems<'a, 'tcx>, package: usize) -> Self {
        Self {
            items,
            package,
            error: None,
        }
    }

    fn find(&self, kind: DefKind, path: &[TokenKey]) -> Result<DefId, String> {
        let defs = &self.items.defs;
        let def = match (kind, path) {
            (DefKind::Trait, [name]) => self.items.builtin_traits().get(name).map(|t| t.def),
            _ => defs.lookup(kind, path),
        };
        def.ok_or_else(|| {
            let names = path.iter().map(|&key| defs.resolver().resolve(key));
            let names: Vec<_> = names.collect();
            let path = names.join("::");
            let package = defs.packages[self.package].name;
            match names[..] {
                // A dependency changed after the compile of this package.
                [owner, _, ..] if owner != package => format!(
                    "cannot find `{path}`; the interfaces of `{package}` and `{owner}` \
                     do not match"
                ),
                _ => format!("cannot find `{path}`"),
            }
        })
    }

    fn item(&mut self, kind: DefKind, path: &str) -> Option<DefId> {
        let path: Vec<_> = path.split("::").map(|name| self.key(name)).collect();
        let def = self.find(kind, &path);
        def.map_err(|error| self.error.get_or_insert(error)).ok()
    }
}

impl TraitNames for SessionNames<'_, '_, '_> {
    fn key(&mut self, name: &str) -> TokenKey {
        self.items.defs.key(name)
    }

    fn trait_id(&mut self, path: &str) -> Option<TraitId> {
        let def = self.item(DefKind::Trait, path)?;
        Some(match def.is_extern() {
            true => trait_id(def),
            false => {
                let mut builtin = self.items.builtin_traits().values();
                builtin.find(|builtin| builtin.def == def)?.id
            }
        })
    }

    fn function(&mut self, path: &str) -> Option<DefId> {
        self.item(DefKind::Function, path)
    }

    fn bounds(&mut self, generic: GenericId) -> Vec<TraitId> {
        let info = self.items.generic(generic);
        info.map_or(Vec::new(), |info| info.bounds.clone())
    }
}

/// The builder makes its items directly in the tables of the session.
pub(super) struct SessionSpace<'s, 'a, 'tcx>(SessionNames<'s, 'a, 'tcx>);

impl<'a> Space for SessionSpace<'_, 'a, '_> {
    type Tables = Loaded<'a>;
    type Bound = TraitId;

    fn key(&mut self, name: &str) -> TokenKey {
        self.0.key(name)
    }

    fn item(&mut self, kind: DefKind, path: &[TokenKey]) -> Result<DefId, String> {
        self.0.find(kind, path)
    }

    fn bound(&mut self, path: &[TokenKey]) -> Result<TraitId, String> {
        let items = self.0.items;
        let bound = match path {
            [name] => items
                .builtin_traits()
                .get(name)
                .map(|builtin| builtin.bound),
            _ => items.defs.lookup(DefKind::Trait, path).map(trait_id),
        };
        bound.ok_or_else(|| {
            let names = path.iter().map(|&key| items.defs.resolver().resolve(key));
            format!(
                "unknown trait bound `{}`",
                names.collect::<Vec<_>>().join("::")
            )
        })
    }

    fn generic(&mut self, name: Option<TokenKey>, bounds: Vec<TraitId>) -> GenericId {
        let name = name.unwrap_or_else(|| self.0.key("_"));
        let generics = &self.0.items.generics;
        let id = GenericId::from_extern(generics.len());
        generics.push(Box::new(GenericInfo { name, bounds }));
        id
    }

    fn file(&self, position: u32) -> FileId {
        self.0.items.defs.file(self.0.package, position)
    }
}
