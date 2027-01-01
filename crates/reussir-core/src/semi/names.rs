//! Namespaces, and the errors for a name with two meanings in one of them.
//!
//! A name is in the module namespace before `::`, in the type namespace as a
//! record, a trait or a primitive type, and in the value namespace as a
//! function or as a constructor without braces. Two items can share a name if
//! no namespace contains both.
//!
//! *agentic-note*: design-namespaces

use bitflags::bitflags;
use reussir_syntax::diagnostics::Related;
use reussir_syntax::kind::TokenKey;
use reussir_syntax::source::FileId;
use rustc_hash::FxHashMap;

use crate::semi::ctxt::{Elaborator, RecordFields};
use crate::semi::resolve::DefKind;
use crate::surface::{self, Span};

bitflags! {
    /// The namespaces that contain the name of an item.
    #[derive(Clone, Copy, PartialEq, Eq, Debug, Default)]
    pub struct Namespaces: u8 {
        const MODULE = 1;
        const TYPE = 1 << 1;
        const VALUE = 1 << 2;
    }
}

impl Namespaces {
    /// The name of one namespace of the set, for a message.
    pub(super) fn describe(self) -> &'static str {
        match self {
            _ if self.contains(Self::TYPE) => "type",
            _ if self.contains(Self::VALUE) => "value",
            _ => "module",
        }
    }
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(super) enum ItemKind {
    Module,
    /// `braces`: whether the definition has its fields in `{ }`. Without
    /// them, the name of the struct is also the name of its constructor.
    Struct {
        braces: bool,
    },
    Enum,
    Variant {
        braces: bool,
    },
    Trait,
    Function,
}

impl From<&surface::RecordFields> for ItemKind {
    fn from(fields: &surface::RecordFields) -> Self {
        use surface::RecordFields::*;
        match fields {
            Named(_) => Self::Struct { braces: true },
            Unnamed(_) | Unit => Self::Struct { braces: false },
            Variants(_) => Self::Enum,
        }
    }
}

impl From<&RecordFields<'_>> for ItemKind {
    fn from(fields: &RecordFields<'_>) -> Self {
        use RecordFields::*;
        match fields {
            Named(_) => Self::Struct { braces: true },
            Unnamed(_) | Unit | Opaque => Self::Struct { braces: false },
            Variants(_) => Self::Enum,
        }
    }
}

impl ItemKind {
    pub(super) fn variant<N>(form: &surface::CtorForm<N>) -> Self {
        Self::Variant {
            braces: matches!(form, surface::CtorForm::Named(_)),
        }
    }

    pub(super) fn namespaces(self) -> Namespaces {
        match self {
            Self::Module => Namespaces::MODULE,
            Self::Struct { braces: false } => Namespaces::all(),
            Self::Struct { braces: true } | Self::Enum | Self::Trait => {
                Namespaces::MODULE | Namespaces::TYPE
            }
            Self::Variant { braces: false } => Namespaces::TYPE | Namespaces::VALUE,
            Self::Variant { braces: true } => Namespaces::TYPE,
            Self::Function => Namespaces::VALUE,
        }
    }

    fn describe(self) -> &'static str {
        match self {
            Self::Module => "module",
            Self::Struct { .. } => "struct",
            Self::Enum => "enum",
            Self::Variant { .. } => "variant",
            Self::Trait => "trait",
            Self::Function => "function",
        }
    }

    /// The item as a name of the namespaces `spaces`, for a message.
    pub(super) fn describe_in(self, spaces: Namespaces) -> &'static str {
        match self {
            Self::Struct { .. } if spaces == Namespaces::VALUE => "constructor of the struct",
            _ => self.describe(),
        }
    }

    /// The table that declares the item. A module and a variant have none.
    fn def_kind(self) -> Option<DefKind> {
        match self {
            Self::Module | Self::Variant { .. } => None,
            Self::Struct { .. } | Self::Enum => Some(DefKind::Record),
            Self::Trait => Some(DefKind::Trait),
            Self::Function => Some(DefKind::Function),
        }
    }
}

/// An item and the place of its definition.
#[derive(Clone, Copy, Debug)]
pub(super) struct Item {
    pub kind: ItemKind,
    pub file: FileId,
    pub span: Option<Span>,
}

impl Item {
    /// The place of the item, for an error about its name.
    pub(super) fn place(&self, name: &str) -> Option<Related> {
        self.span.map(|span| Related {
            file: self.file,
            span: (span.start, span.end),
            message: format!("the {} `{name}` is defined here", self.kind.describe()),
        })
    }

    /// Whether the two items, which have the same path, are different items in
    /// one namespace. Two items of one table are not a clash here: the table
    /// rejects the second one when it is declared.
    fn clashes_with(&self, other: &Item) -> bool {
        self.kind.def_kind() != other.kind.def_kind()
            && (self.kind.namespaces()).intersects(other.kind.namespaces())
    }
}

/// An item that a source file defines.
#[derive(Clone, Debug)]
pub(super) struct Definition {
    pub name: TokenKey,
    /// The module that contains the item, and then its name.
    pub path: Vec<TokenKey>,
    pub item: Item,
}

/// The items of a run by their absolute paths.
pub(super) type Names<'d> = FxHashMap<&'d [TokenKey], Vec<Item>>;

impl Elaborator<'_, '_> {
    /// Report each definition with a name that has a different meaning in one
    /// of its namespaces. Runs before the items are declared, so the tables
    /// hold only the items of earlier inputs of a session.
    /// Returns the items by their paths.
    pub(super) fn check_definitions<'d>(&mut self, definitions: &'d [Definition]) -> Names<'d> {
        let mut names = Names::default();
        for Definition { name, path, item } in definitions {
            let same_name = names.entry(path).or_default();
            // The name of a variant is in its enum, not in a module.
            if matches!(item.kind, ItemKind::Variant { .. }) {
                same_name.push(*item);
                continue;
            }
            self.set_current_file(item.file);
            self.check_special_name(*name, item);
            // An item without a span comes from the compiler, and a program
            // can use its name.
            let earlier = self.declared_items(path).filter(|i| i.span.is_some());
            let mut others = earlier.chain(same_name.iter().copied());
            let other = others.find(|other| item.clashes_with(other));
            drop(others);
            if let Some(other) = other {
                self.error_name_clash(*name, item, &other);
            }
            same_name.push(*item);
        }
        names
    }

    /// The items in the tables with the absolute path `path`.
    pub(super) fn declared_items(&self, path: &[TokenKey]) -> impl Iterator<Item = Item> + use<> {
        let record = self.defs.lookup_record(path);
        let record = record.and_then(|def| self.records.get(&def));
        let record = record.and_then(|r| Some((r.fields.as_ref()?.into(), r.file, r.span)));
        let trait_ = self.defs.lookup_trait(path);
        let trait_ = trait_.and_then(|def| self.traits.trait_by_def(def));
        let trait_ = trait_.map(|id| self.traits.trait_def(id));
        let trait_ = trait_.map(|t| (ItemKind::Trait, t.file, t.span));
        let function = self.defs.lookup_function(path);
        let function = function.and_then(|def| self.functions.get(&def));
        let function = function.map(|f| (ItemKind::Function, f.file, f.span));
        let items = [record, trait_, function, self.declared_variant(path)];
        let items = items.into_iter().flatten();
        items.map(|(kind, file, span)| Item { kind, file, span })
    }

    fn declared_variant(&self, path: &[TokenKey]) -> Option<(ItemKind, FileId, Option<Span>)> {
        let (name, parent) = path.split_last()?;
        let record = self.records.get(&self.defs.lookup_record(parent)?)?;
        let Some(RecordFields::Variants(variants)) = &record.fields else {
            return None;
        };
        let variant = variants.iter().find(|v| v.name == *name)?;
        Some((ItemKind::variant(&variant.form), record.file, record.span))
    }

    /// Report an item in the module namespace with a name that refers to a
    /// module in each file.
    fn check_special_name(&mut self, name: TokenKey, item: &Item) {
        if !item.kind.namespaces().contains(Namespaces::MODULE) {
            return;
        }
        let Some(meaning) = self.special_name(name) else {
            return;
        };
        let name = self.sym(name);
        let kind = item.kind.describe();
        self.error(
            item.span,
            format!("`{name}` is the name of {meaning} and cannot be the name of this {kind}"),
        );
    }

    /// The module that `name` refers to in each file, for a message: `root`,
    /// `super`, and the names of the dependencies have this meaning.
    pub(super) fn special_name(&self, name: TokenKey) -> Option<&'static str> {
        match self.sym(name) {
            "root" => Some("the root module"),
            "super" => Some("the parent module"),
            "core" => Some("a dependency"),
            _ => self.defs.is_extern_package(name).then_some("a dependency"),
        }
    }

    fn error_name_clash(&mut self, name: TokenKey, item: &Item, other: &Item) {
        let name = self.sym(name);
        let spaces = item.kind.namespaces() & other.kind.namespaces();
        self.error_with_related(
            item.span,
            format!(
                "the name `{name}` is defined more than once\n\
                 note: the {} and the {} are both in the {} namespace",
                other.kind.describe_in(spaces),
                item.kind.describe_in(spaces),
                spaces.describe(),
            ),
            other.place(name).into_iter().collect(),
        );
    }
}
