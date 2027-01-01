//! The items of the loaded packages by path.
//!
//! An item gets its [`DefId`] at the first request for its path. The checker
//! uses this through [`DefTable`](crate::semi::resolve::DefTable).

use std::cell::{OnceCell, RefCell};

use elsa::FrozenVec;
use reussir_syntax::kind::{Resolver, TokenKey};
use reussir_syntax::source::FileId;
use reussir_syntax::{SessionInterner, SharedInterner};
use rustc_hash::{FxHashMap, FxHashSet};

use super::ExternPackage;
use crate::ir_table::{Entries, PathId};
use crate::semi::hir::interface::{DecodedItem, ItemRef};
use crate::semi::resolve::{DefInfo, DefKind, QualifiedPath};
use crate::semi::ty::DefId;

type Path = Box<[TokenKey]>;

pub struct ExternDefs<'a> {
    interner: &'a SessionInterner,
    pub(super) packages: Vec<ExternPackage<'a>>,
    by_name: FxHashMap<TokenKey, usize>,
    items: FrozenVec<Box<ExternItem>>,
    /// The answer to each request, for each [`DefKind`]. `None` if there is no
    /// such item.
    answers: [RefCell<FxHashMap<Path, Option<DefId>>>; 3],
    /// The items by package, kind and row.
    rows: RefCell<FxHashMap<(usize, DefKind, usize), DefId>>,
    /// For each package the paths that contain an item.
    modules: Vec<OnceCell<FxHashSet<Path>>>,
    /// The package and the row of each trait that has a method or a constant with
    /// this name.
    members: OnceCell<FxHashMap<TokenKey, Vec<(usize, usize)>>>,
    errors: RefCell<Vec<String>>,
}

struct ExternItem {
    info: DefInfo,
    package: usize,
    row: usize,
    /// `None` if the interface has the item in memory.
    decoded: Option<DecodedItem>,
}

impl<'a> ExternDefs<'a> {
    pub(super) fn new(interner: &'a SessionInterner, packages: &[ExternPackage<'a>]) -> Self {
        let names = packages.iter().map(|package| interner.intern(package.name));
        Self {
            interner,
            by_name: names.zip(0..).collect(),
            items: FrozenVec::new(),
            answers: Default::default(),
            rows: RefCell::default(),
            modules: packages.iter().map(|_| OnceCell::new()).collect(),
            members: OnceCell::new(),
            errors: RefCell::default(),
            packages: packages.to_vec(),
        }
    }

    /// The item with this absolute path.
    pub fn lookup(&self, kind: DefKind, path: &[TokenKey]) -> Option<DefId> {
        let [name, _, ..] = path else {
            return None;
        };
        let &package = self.by_name.get(name)?;
        if let Some(&answer) = self.answers[kind as usize].borrow().get(path) {
            return answer;
        }
        let text = QualifiedPath(path.to_vec()).display(&**self.interner);
        let found = self.packages[package].interface.find(kind, &text);
        let found = self.or_report(package, found).flatten();
        let def = found.map(|(row, decoded)| self.add(kind, path, package, row, decoded));
        self.answer(kind, path, def);
        def
    }

    /// The item in a row of the interface of a package.
    pub(super) fn at(&self, package: usize, kind: DefKind, row: usize) -> Option<DefId> {
        if let Some(&def) = self.rows.borrow().get(&(package, kind, row)) {
            return Some(def);
        }
        let interface = self.packages[package].interface;
        let decoded = self.or_report(package, interface.decode(kind, row))?;
        let item = match &decoded {
            Some(item) => item.as_ref(),
            None => interface.item(kind, row)?,
        };
        let path = self.keys(package, item.path())?;
        if path.len() < 2 || self.by_name.get(&path[0]) != Some(&package) {
            let path = QualifiedPath(path.into()).display(self.resolver());
            let error = format!("`{path}` is not an item of this package");
            self.report(self.cannot_read(package, &error));
            return None;
        }
        let answer = self.answers[kind as usize].borrow().get(&*path).copied();
        if let Some(Some(def)) = answer {
            return Some(def);
        }
        let def = self.add(kind, &path, package, row, decoded);
        self.answer(kind, &path, Some(def));
        Some(def)
    }

    fn add(
        &self,
        kind: DefKind,
        path: &[TokenKey],
        package: usize,
        row: usize,
        decoded: Option<DecodedItem>,
    ) -> DefId {
        let path = QualifiedPath(path.to_vec());
        let def = DefId::from_extern(self.items.len());
        self.rows.borrow_mut().insert((package, kind, row), def);
        self.items.push(Box::new(ExternItem {
            info: DefInfo { path, kind },
            package,
            row,
            decoded,
        }));
        def
    }

    fn answer(&self, kind: DefKind, path: &[TokenKey], def: Option<DefId>) {
        let mut answers = self.answers[kind as usize].borrow_mut();
        answers.insert(path.into(), def);
    }

    fn get(&self, def: DefId) -> &ExternItem {
        &self.items[def.extern_index()]
    }

    pub fn info(&self, def: DefId) -> &DefInfo {
        &self.get(def).info
    }

    /// The package of an item.
    pub(super) fn package(&self, def: DefId) -> usize {
        self.get(def).package
    }

    pub(super) fn item(&self, def: DefId) -> ItemRef<'_> {
        let item = self.get(def);
        match &item.decoded {
            Some(decoded) => decoded.as_ref(),
            None => (self.packages[item.package].interface)
                .item(item.info.kind, item.row)
                .expect("the interface gave this row"),
        }
    }

    /// The package and the row of an item. A sort by this key does not depend on
    /// the order of the requests.
    pub fn position(&self, def: DefId) -> (usize, usize) {
        let item = self.get(def);
        (item.package, item.row)
    }

    pub fn has_package(&self, name: TokenKey) -> bool {
        self.by_name.contains_key(&name)
    }

    /// Whether an item of a loaded package has a path that starts with `path`.
    pub fn is_module(&self, path: &[TokenKey]) -> bool {
        let package = path.first().and_then(|name| self.by_name.get(name));
        package.is_some_and(|&package| self.modules(package).contains(path))
    }

    fn modules(&self, package: usize) -> &FxHashSet<Path> {
        self.modules[package].get_or_init(|| {
            let interface = self.packages[package].interface;
            let parents = (0..interface.lens().paths)
                .filter_map(|index| interface.path_entry(PathId(index as u32)).ok()?.parent);
            let parents: FxHashSet<PathId> = parents.collect();
            let paths = parents.into_iter().map(|id| self.keys(package, id));
            // The table also has the paths of the items that this package uses.
            paths
                .flatten()
                .filter(|path| self.by_name.get(&path[0]) == Some(&package))
                .collect()
        })
    }

    /// The package and the row of each trait that has a method or a constant with
    /// this name.
    pub(super) fn traits_with_member(&self, name: TokenKey) -> &[(usize, usize)] {
        let members = self.members.get_or_init(|| {
            let mut members: FxHashMap<_, Vec<_>> = FxHashMap::default();
            for (package, ext) in self.packages.iter().enumerate() {
                let list = self.or_report(package, ext.interface.members());
                for (name, row) in list.into_iter().flatten() {
                    let traits = members.entry(self.interner.intern(name)).or_default();
                    traits.push((package, row));
                }
            }
            for traits in members.values_mut() {
                traits.dedup();
            }
            members
        });
        members.get(&name).map_or(&[], Vec::as_slice)
    }

    /// The names of all items of a kind, without their modules.
    pub fn names(&self, kind: DefKind) -> impl Iterator<Item = TokenKey> {
        let packages = self.packages.iter().enumerate();
        packages.flat_map(move |(package, ext)| {
            let rows = 0..ext.interface.count(kind);
            rows.filter_map(move |row| {
                let decoded = ext.interface.decode(kind, row).ok()?;
                let item = match &decoded {
                    Some(item) => item.as_ref(),
                    None => ext.interface.item(kind, row)?,
                };
                self.keys(package, item.path())?.last().copied()
            })
        })
    }

    pub(super) fn key(&self, name: &str) -> TokenKey {
        self.interner.intern(name)
    }

    pub(super) fn resolver(&self) -> &dyn Resolver<TokenKey> {
        &**self.interner
    }

    pub(super) fn path_text(&self, def: DefId) -> String {
        self.info(def).path.display(self.resolver())
    }

    /// The segments of a path in the tables of a package.
    pub(super) fn keys(&self, package: usize, id: PathId) -> Option<Path> {
        let interface = self.packages[package].interface;
        let mut keys = Vec::new();
        let result = interface.visit_segments(id, |segment| {
            keys.push(self.key(interface.name(segment)?));
            Ok(())
        });
        self.or_report(package, result)?;
        Some(keys.into())
    }

    /// The file at a position in the table of the package. It is unknown if the
    /// driver gave no map or the interface has no locations.
    pub(super) fn file(&self, package: usize, position: u32) -> FileId {
        let files = self.packages[package].files;
        let file = files.get(position as usize).copied();
        file.unwrap_or(FileId::UNKNOWN)
    }

    /// The items with a `#[lang]` marker, and the name in the marker.
    pub(super) fn lang_items(&self, package: usize) -> Result<Vec<(DefId, String)>, String> {
        let rows = self.packages[package].interface.lang_items()?;
        let defs = rows
            .iter()
            .filter_map(|&(kind, row)| self.at(package, kind, row));
        Ok(defs
            .filter_map(|def| Some((def, self.item(def).lang()?.to_owned())))
            .collect())
    }

    pub(super) fn cannot_read(&self, package: usize, error: &str) -> String {
        let name = self.packages[package].name;
        format!("cannot read the interface of `{name}`: {error}")
    }

    fn or_report<T>(&self, package: usize, result: Result<T, String>) -> Option<T> {
        result
            .inspect_err(|error| self.report(self.cannot_read(package, error)))
            .ok()
    }

    pub(super) fn report(&self, error: String) {
        let mut errors = self.errors.borrow_mut();
        if !errors.contains(&error) {
            errors.push(error);
        }
    }

    pub(super) fn take_errors(&self) -> Vec<String> {
        self.errors.take()
    }
}
