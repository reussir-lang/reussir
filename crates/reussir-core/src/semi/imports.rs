//! What each import refers to, and how a reference uses it.
//!
//! *agentic-note*: design-import

use reussir_syntax::PRIM_TYPES;
use reussir_syntax::diagnostics::Related;
use reussir_syntax::kind::TokenKey;
use reussir_syntax::source::FileId;
use rustc_hash::FxHashSet;
use smallvec::SmallVec;

use crate::semi::ctxt::Elaborator;
use crate::semi::lang::{IntrinsicItem, LangItemKind};
use crate::semi::names::{ItemKind, Names, Namespaces};
use crate::semi::resolve::{PathSeg, candidates};
use crate::surface::{ImportDecl, Path, Spanned};

/// A name that an `import` declaration gives to `file`.
#[derive(Clone, Debug)]
pub struct ImportBinding {
    pub file: FileId,
    pub name: Spanned<TokenKey>,
    /// The path in the declaration.
    path: Path,
    /// The module of `file`.
    module: Vec<TokenKey>,
    targets: Targets,
}

/// The paths that replace an imported name, each one with its namespaces.
///
/// The path of an item starts with `root`, `core` or a dependency. These names
/// always refer to a module, so an import cannot expand the path again. A path
/// that names nothing replaces the name in all namespaces. The list is empty
/// if the imports refer to each other in a cycle.
type Targets = SmallVec<[(Namespaces, Path); 1]>;

impl ImportBinding {
    fn target(&self, space: Namespaces) -> Option<&Path> {
        let mut targets = self.targets.iter();
        targets.find_map(|(spaces, path)| spaces.contains(space).then_some(path))
    }

    fn namespaces(&self) -> Namespaces {
        self.targets.iter().map(|&(spaces, _)| spaces).collect()
    }

    /// The namespaces in which the two imports refer to different items.
    fn clash(&self, other: &ImportBinding) -> Namespaces {
        let pairs = (self.targets.iter()).flat_map(|a| other.targets.iter().map(move |b| (a, b)));
        pairs
            .filter(|((_, a), (_, b))| a != b)
            .map(|(&(a, _), &(b, _))| a & b)
            .collect()
    }
}

fn first_name(path: &Path) -> TokenKey {
    path.segments.first().copied().unwrap_or(path.basename)
}

/// `target` in the position of the first segment of `path`.
fn replace_head(target: &Path, path: &Path) -> Path {
    let mut segments = target.segments.clone();
    segments.push(target.basename);
    segments.extend_from_slice(&path.segments[1..]);
    Path {
        basename: path.basename,
        segments,
    }
}

impl Elaborator<'_, '_> {
    pub(super) fn declare_import(&mut self, decl: &ImportDecl, file: FileId, module: &[TokenKey]) {
        self.imports.push(ImportBinding {
            file,
            name: decl.name,
            path: decl.path.clone(),
            module: module.to_vec(),
            targets: Targets::new(),
        });
    }

    /// Expand a reference to a type, a trait or a constructor through the
    /// imports of the current file. `None` if no import gives the first name
    /// of the path.
    pub(super) fn expand_path(&self, path: &Path) -> Option<Path> {
        self.expand(path, Namespaces::TYPE)
    }

    /// As [`Self::expand_path`], for a reference to a function.
    pub(super) fn expand_function_path(&self, path: &Path) -> Option<Path> {
        self.expand(path, Namespaces::VALUE)
    }

    /// `space`: the namespace of the reference if it is only one name. The
    /// first name of a longer path is a module, a record or a trait.
    fn expand(&self, path: &Path, space: Namespaces) -> Option<Path> {
        let name = first_name(path);
        let mut imports =
            (self.imports.iter()).filter(|i| i.file == self.current_file && i.name.value == name);
        if path.segments.is_empty() {
            return imports.find_map(|i| i.target(space)).cloned();
        }
        let module = imports.find_map(|i| i.target(Namespaces::MODULE))?;
        // `import super;` does not change the paths that start with `super`.
        if self.special_name(name).is_some() {
            return None;
        }
        Some(replace_head(module, path))
    }

    /// Find what each import refers to. This runs before the items of `files`
    /// are declared, so `names` gives them. The imports of earlier inputs are
    /// included, because they can refer to a new item. `modules` are the
    /// modules of the files.
    pub(super) fn resolve_imports(&mut self, names: &Names<'_>, modules: Vec<&[TokenKey]>) {
        if self.imports.is_empty() {
            return;
        }
        let mut imports = std::mem::take(&mut self.imports);
        let items = Items {
            elab: self,
            names,
            modules: (modules.into_iter()).chain(self.defs.modules()).collect(),
        };
        for imports in imports.chunk_by_mut(|a, b| a.file == b.file) {
            let mut visited = vec![false; imports.len()];
            for index in 0..imports.len() {
                items.resolve(imports, &mut visited, index);
            }
        }
        self.imports = imports;
    }

    /// Report and remove each import from the index `first` on with a name
    /// that has a different meaning in one of its namespaces. The imports
    /// before `first` apply only to earlier inputs of a session, so a new
    /// definition can have their names.
    pub(super) fn check_imports(&mut self, first: usize, names: &Names<'_>) {
        for import in self.imports.split_off(first) {
            self.set_current_file(import.file);
            if self.check_import(&import, names) {
                self.imports.push(import);
            }
        }
    }

    fn check_import(&mut self, import: &ImportBinding, names: &Names<'_>) -> bool {
        let clash = (self.reserved_name(import))
            .map(|meaning| {
                (
                    format!("{meaning} and cannot be the name of this import"),
                    None,
                )
            })
            .or_else(|| self.import_clash(import))
            .or_else(|| self.definition_clash(import, names));
        // The name of a variant is not a name of the module, so the import can
        // stay after the error for it.
        let keep = clash.is_none();
        if let Some((message, place)) = clash.or_else(|| self.variant_clash(import, names)) {
            let span = Some(import.name.span());
            self.error_with_related(span, message, place.into_iter().collect());
        }
        keep
    }

    /// What the name of `import` means in each file, if the import gives it a
    /// different meaning.
    fn reserved_name(&self, import: &ImportBinding) -> Option<String> {
        let name = self.sym(import.name.value);
        if let Some(meaning) = self.special_name(import.name.value)
            && self.renames_module(import)
        {
            return Some(format!("`{name}` is the name of {meaning}"));
        }
        if !import.namespaces().contains(Namespaces::TYPE) {
            return None;
        }
        // The parser reports a definition with such a name.
        match name {
            _ if PRIM_TYPES.contains(&name) => {
                Some(format!("`{name}` is the name of a primitive type"))
            }
            "fp8" => Some("`fp8` is reserved for 8-bit floating-point types".into()),
            _ => None,
        }
    }

    /// Whether `import` gives the name of a module that each file knows to a
    /// different item. `import core;` does not.
    fn renames_module(&self, import: &ImportBinding) -> bool {
        let Some(target) = import.target(Namespaces::MODULE) else {
            return false;
        };
        let name = [self.classify_seg(import.name.value)];
        let module = candidates(&import.module, &name).last();
        module.is_none_or(|path| self.stable_path(&import.module, &path) != *target)
    }

    /// The error for an earlier import that gives the name to a different item.
    fn import_clash(&self, import: &ImportBinding) -> Option<(String, Option<Related>)> {
        let (earlier, spaces) = (self.imports.iter())
            .filter(|i| i.file == import.file && i.name.value == import.name.value)
            .map(|i| (i.name.span(), i.clash(import)))
            .find(|(_, spaces)| !spaces.is_empty())?;
        let (name, space) = (self.sym(import.name.value), spaces.describe());
        let message = format!(
            "the name `{name}` is defined more than once\n\
             note: the two imports refer to different items in the {space} namespace"
        );
        let place = Related {
            file: import.file,
            span: (earlier.start, earlier.end),
            message: format!("an earlier import of `{name}` is here"),
        };
        Some((message, Some(place)))
    }

    /// The error for a definition of the module with the name of `import`, if
    /// the import refers to a different item.
    fn definition_clash(
        &self,
        import: &ImportBinding,
        names: &Names<'_>,
    ) -> Option<(String, Option<Related>)> {
        let mut path = import.module.clone();
        path.push(import.name.value);
        let own = self.stable_path(&import.module, &path);
        let targets = import.targets.iter().filter(|(_, target)| *target != own);
        let targets: Namespaces = targets.map(|&(spaces, _)| spaces).collect();
        let earlier = self.declared_items(&path).filter(|i| i.span.is_some());
        let items = names.get(&path[..]).into_iter().flatten().copied();
        let item = items
            .chain(earlier)
            .find(|item| item.kind.namespaces().intersects(targets))?;
        let spaces = item.kind.namespaces() & targets;
        let name = self.sym(import.name.value);
        let message = format!(
            "the name `{name}` is defined more than once\n\
             note: the import and the {} are both in the {} namespace",
            item.kind.describe_in(spaces),
            spaces.describe(),
        );
        Some((message, item.place(name)))
    }

    /// The error for an import that gives a variant the name of a different
    /// variant of the same enum.
    fn variant_clash(
        &self,
        import: &ImportBinding,
        names: &Names<'_>,
    ) -> Option<(String, Option<Related>)> {
        let variant = |path: &[TokenKey]| {
            let items = names.get(path).into_iter().flatten().copied();
            let mut items = items.chain(self.declared_items(path));
            items.find(|item| matches!(item.kind, ItemKind::Variant { .. }))
        };
        let target = import.target(Namespaces::TYPE)?;
        if target.basename == import.name.value {
            return None;
        }
        let parent = candidates(&import.module, &self.classify_segs(target)).next()?;
        let path = |name| [&parent[..], &[name]].concat();
        variant(&path(target.basename))?;
        let other = variant(&path(import.name.value))?;
        let name = self.sym(import.name.value);
        let (parent, target) = (self.sym(*parent.last()?), self.sym(target.basename));
        let message = format!(
            "the name `{name}` is defined more than once\n\
             note: the import gives this name to `{parent}::{target}`, but the enum `{parent}` \
             has a variant `{name}`"
        );
        Some((message, other.place(name)))
    }

    /// The absolute path `path`, written so that no import in `module` can
    /// expand it.
    fn stable_path(&self, module: &[TokenKey], path: &[TokenKey]) -> Path {
        let mut segments: SmallVec<[TokenKey; 2]> = SmallVec::from_slice(path);
        if let (Some(first), Some(package)) = (segments.first_mut(), module.first())
            && first == package
            && self.sym(*package) != "core"
        {
            *first = self.root_name;
        }
        Path {
            basename: segments.pop().unwrap_or(self.root_name),
            segments,
        }
    }
}

/// The items that an import can refer to.
struct Items<'e, 'a, 'tcx> {
    elab: &'e Elaborator<'a, 'tcx>,
    /// The items of the files.
    names: &'e Names<'e>,
    /// The modules of the files and of the items of this package.
    modules: FxHashSet<&'e [TokenKey]>,
}

impl Items<'_, '_, '_> {
    /// Set the targets of the import `index`. The imports that its path starts
    /// with come first. `imports` contains the imports of one file.
    fn resolve(&self, imports: &mut [ImportBinding], visited: &mut [bool], index: usize) {
        if std::mem::replace(&mut visited[index], true) {
            return;
        }
        imports[index].targets.clear();
        let head = first_name(&imports[index].path);
        let aliases: Vec<usize> = (0..imports.len())
            .filter(|&i| i != index && imports[i].name.value == head)
            .collect();
        for &alias in &aliases {
            self.resolve(imports, visited, alias);
        }
        let aliases: Vec<&ImportBinding> = aliases.iter().map(|&i| &imports[i]).collect();
        imports[index].targets = self.targets(&imports[index], &aliases);
    }

    /// `aliases`: the imports with the first name of the path of `import`.
    fn targets(&self, import: &ImportBinding, aliases: &[&ImportBinding]) -> Targets {
        let is_bare = import.path.segments.is_empty();
        let is_module_name = self.elab.special_name(first_name(&import.path)).is_some();
        let alias = |space| match space {
            Namespaces::MODULE if is_module_name => None,
            _ => aliases.iter().find_map(|i| i.target(space)),
        };
        let path = match alias(Namespaces::MODULE) {
            Some(module) if !is_bare => replace_head(module, &import.path),
            _ => import.path.clone(),
        };
        let mut targets = Targets::new();
        for space in Namespaces::all().iter() {
            let target = match alias(space) {
                Some(path) if is_bare => Some(path.clone()),
                _ => self.find(&import.module, &path, space),
            };
            let Some(target) = target else { continue };
            match targets.iter_mut().find(|(_, path)| *path == target) {
                Some((spaces, _)) => *spaces |= space,
                None => targets.push((space, target)),
            }
        }
        let is_cycle = aliases.iter().any(|i| i.targets.is_empty());
        if targets.is_empty() && !is_cycle {
            targets.push((Namespaces::all(), path));
        }
        targets
    }

    /// The item that `path` in `module` names in the namespace `space`.
    fn find(&self, module: &[TokenKey], path: &Path, space: Namespaces) -> Option<Path> {
        let mut segments = self.elab.classify_segs(path);
        segments.push(match self.elab.classify_seg(path.basename) {
            keyword @ (PathSeg::Root | PathSeg::Super) if space == Namespaces::MODULE => keyword,
            _ => PathSeg::Name(path.basename),
        });
        let item = candidates(module, &segments).find(|p| self.namespaces(p).contains(space));
        if let Some(item) = item {
            return Some(self.elab.stable_path(module, &item));
        }
        if !path.segments.is_empty() || space == Namespaces::VALUE {
            return None;
        }
        // The prelude contains records and traits.
        let def = [LangItemKind::Record, LangItemKind::Trait]
            .into_iter()
            .find_map(|kind| self.elab.prelude_lookup(path.basename, kind))
            .or_else(|| self.elab.defs.lookup_trait(&[path.basename]))?;
        Some(self.elab.stable_path(module, &self.elab.defs.path(def).0))
    }

    /// The namespaces that contain the item with the absolute path `path`.
    fn namespaces(&self, path: &[TokenKey]) -> Namespaces {
        // The compiler declares its traits outside of all packages. They are in
        // the prelude.
        let declared = self.elab.declared_items(path);
        let declared = declared.filter(|item| path.len() > 1 || item.span.is_some());
        let items = self.names.get(path).into_iter().flatten().copied();
        let items = items.chain(declared).map(|item| item.kind.namespaces());
        let is_module = self.modules.contains(path) || self.elab.defs.is_extern_module(path);
        let module = is_module.then_some(Namespaces::MODULE);
        let mut spaces: Namespaces = items.chain(module).collect();
        if spaces.is_empty() {
            spaces = self.other_namespaces(path);
        }
        spaces
    }

    /// The namespaces of a name that no definition gives.
    fn other_namespaces(&self, path: &[TokenKey]) -> Namespaces {
        let Some((_, parent)) = path.split_last() else {
            return Namespaces::empty();
        };
        let names: SmallVec<[&str; 4]> = path.iter().map(|&k| self.elab.sym(k)).collect();
        if IntrinsicItem::is_module(&names) {
            return Namespaces::MODULE;
        }
        if let ["core", "intrinsic", family, name] = names[..]
            && IntrinsicItem::from_parts(family, name).is_some()
        {
            return Namespaces::VALUE;
        }
        // The compiler knows the constructors of a built-in type former.
        let record = self.elab.defs.lookup_record(parent);
        if record.is_some_and(|def| self.elab.lang.is_former_anchor(def)) {
            return Namespaces::empty();
        }
        // All names in a record or a trait, but not the variants, are values.
        match self.namespaces(parent).contains(Namespaces::TYPE) {
            true => Namespaces::VALUE,
            false => Namespaces::empty(),
        }
    }
}
