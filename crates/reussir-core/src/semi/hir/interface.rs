//! The body of a binary HIR program or package interface.
//!
//! A reader can get one item and does not decode the others. The parts are, in
//! this order:
//!
//! | Part | Form |
//! |---|---|
//! | the names, the paths and the types | [`ProgramTables`] |
//! | the records, the traits, the signatures of the functions | for each kind a [`Table`] in the order of the text, and a [`HashIndex`] by path |
//! | the impls | the same, but the key is the path of the trait, a zero byte and the path of the record |
//! | the members | [`Numbers`]: for each method and constant of a trait its name and the row of the trait |
//! | the language items | [`Numbers`]: for each item with a `#[lang]` marker its kind (0 for a record, 1 for a trait, 2 for a function) and its row |
//! | the bodies of the functions | a [`Table`] of [`FuncBody`] |
//! | all other parts of the program | one value of [`Program`] |
//!
//! The entries of the tables and the value at the end are `postcard` values. The
//! key of an impl for a type that is not a record has an empty path.

use std::borrow::Cow;
use std::cell::Cell;

use rustc_hash::FxHashMap;
use serde::Serialize;
use serde::de::DeserializeOwned;

use crate::ir_binary::table::{HashIndex, Numbers, ProgramTables, Values};
use crate::ir_binary::{Error, from_bytes, to_bytes};
use crate::ir_table::{Entries, Lens, NameId, Path, PathId, TokenId, TyId};
use crate::semi::resolve::DefKind;
use crate::utils::string::StringToken;

use super::build::parse_raw;
use super::raw::{
    BodyId, FfiPrelude, Func, FuncBody, ImplItem, InterfaceHeader, Program, Record, TraitItem, Ty,
};

/// Write the body. An error is a position that is not in the tables.
pub fn write(program: &Program) -> Result<Vec<u8>, String> {
    let tables = &program.tables;
    let members: Vec<u32> = program
        .traits
        .iter()
        .zip(0..)
        .flat_map(|(item, row)| member_names(item).flat_map(move |name| [name.0, row]))
        .collect();
    let lang_items: Vec<u32> = lang_items(program)
        .flat_map(|(kind, row)| [kind, row])
        .collect();

    let mut out = Vec::new();
    ProgramTables::write(&mut out, tables);
    write_items(&mut out, &program.records, |item| tables.path(item.path))?;
    write_items(&mut out, &program.traits, |item| tables.path(item.path))?;
    write_items(&mut out, &program.funcs, |item| tables.path(item.path))?;
    write_items(&mut out, &program.impls, |item| {
        let record = impl_record(tables, item)?.map(|path| tables.path(path));
        let record = record.transpose()?.unwrap_or_default();
        Ok(impl_key(&tables.path(item.trait_path)?, &record))
    })?;
    Numbers::write(&mut out, &members);
    Numbers::write(&mut out, &lang_items);
    Values::write(&mut out, &program.bodies);
    out.extend(to_bytes(program));
    Ok(out)
}

/// The names through which a program can find a trait: `x.name()` or
/// `T::NAME`.
fn member_names(item: &TraitItem) -> impl Iterator<Item = NameId> {
    let methods = item.methods.iter().map(|method| method.name);
    methods.chain(item.consts.iter().map(|constant| constant.name))
}

/// The kinds of the language items. The file has the position in this list.
const LANG_KINDS: [DefKind; 3] = [DefKind::Record, DefKind::Trait, DefKind::Function];

/// The kind (a position in [`LANG_KINDS`]) and the row of each item with a
/// `#[lang]` marker.
fn lang_items(program: &Program) -> impl Iterator<Item = (u32, u32)> {
    let records = program.records.iter().map(|item| (0, &item.lang)).zip(0..);
    let traits = program.traits.iter().map(|item| (1, &item.lang)).zip(0..);
    let funcs = program.funcs.iter().map(|item| (2, &item.lang)).zip(0..);
    records
        .chain(traits)
        .chain(funcs)
        .filter(|((_, marker), _)| marker.is_some())
        .map(|((kind, _), row)| (kind, row))
}

/// The record that an impl is for, or `None` for a different type.
fn impl_record(tables: &impl Entries<Ty = Ty>, item: &ImplItem) -> Result<Option<PathId>, String> {
    let self_ty = item.args.first().ok_or("an impl has no self type")?;
    Ok(match *tables.ty(*self_ty)? {
        Ty::Record { path, .. } => Some(path),
        _ => None,
    })
}

fn impl_key(trait_path: &str, record: &str) -> String {
    format!("{trait_path}\0{record}")
}

fn write_items<T: Serialize>(
    out: &mut Vec<u8>,
    items: &[T],
    key: impl Fn(&T) -> Result<String, String>,
) -> Result<(), String> {
    Values::write(out, items);
    let keys: Vec<_> = items.iter().map(key).collect::<Result<_, _>>()?;
    HashIndex::write(out, keys);
    Ok(())
}

/// The items of one kind.
struct Items<'a, T> {
    values: Values<'a, T>,
    index: HashIndex<'a>,
}

impl<'a, T: DeserializeOwned> Items<'a, T> {
    fn read(input: &mut &'a [u8]) -> Result<Self, Error> {
        Ok(Self {
            values: Values::read(input)?,
            index: HashIndex::read(input)?,
        })
    }

    /// The items with this key, and their rows. `is_same` compares the key of an
    /// item.
    fn find(
        &self,
        key: &str,
        is_same: impl Fn(&T) -> Result<bool, Error>,
    ) -> impl Iterator<Item = Result<(usize, T), Error>> {
        self.index.find(key).filter_map(move |row| {
            let item = match self.values.get(row) {
                Ok(item) => item,
                Err(error) => return Some(Err(error)),
            };
            is_same(&item)
                .map(|same| same.then_some((row, item)))
                .transpose()
        })
    }
}

/// The body of a file, from which a caller can read single items.
pub struct Interface<'a> {
    tables: ProgramTables<'a, Ty>,
    records: Items<'a, Record>,
    traits: Items<'a, TraitItem>,
    funcs: Items<'a, Func>,
    impls: Items<'a, ImplItem>,
    members: Numbers<'a>,
    lang_items: Numbers<'a>,
    bodies: Values<'a, FuncBody>,
    rest: &'a [u8],
}

impl<'a> Interface<'a> {
    pub fn new(mut body: &'a [u8]) -> Result<Self, Error> {
        let input = &mut body;
        Ok(Self {
            tables: ProgramTables::read(input)?,
            records: Items::read(input)?,
            traits: Items::read(input)?,
            funcs: Items::read(input)?,
            impls: Items::read(input)?,
            members: Numbers::read(input)?,
            lang_items: Numbers::read(input)?,
            bodies: Values::read(input)?,
            rest: body,
        })
    }

    /// Decode all of the program. The header of the file has the header of an
    /// interface.
    pub fn program(&self) -> Result<Program, Error> {
        let rest = self.rest()?;
        Ok(Program {
            tables: self.tables.decode(rest.tables.strings)?,
            records: self.records.values.all()?,
            funcs: self.funcs.values.all()?,
            bodies: self.bodies.all()?,
            traits: self.traits.values.all()?,
            impls: self.impls.values.all()?,
            ..rest
        })
    }

    /// Decode the value at the end: a program without items, and with only the
    /// strings in its tables.
    fn rest(&self) -> Result<Program, Error> {
        from_bytes(self.rest)
    }

    /// The record with this path, and its row.
    pub fn record(&self, path: &str) -> Result<Option<(usize, Record)>, Error> {
        self.records
            .find(path, |record| self.is_path(record.path, path))
            .next()
            .transpose()
    }

    /// The trait with this path, and its row.
    pub fn trait_item(&self, path: &str) -> Result<Option<(usize, TraitItem)>, Error> {
        self.traits
            .find(path, |item| self.is_path(item.path, path))
            .next()
            .transpose()
    }

    /// The signature of the function with this path, and its row.
    pub fn func(&self, path: &str) -> Result<Option<(usize, Func)>, Error> {
        self.funcs
            .find(path, |func| self.is_path(func.path, path))
            .next()
            .transpose()
    }

    pub fn body(&self, id: BodyId) -> Result<FuncBody, Error> {
        self.bodies.get(id.0 as usize)
    }

    /// The impls of a trait for a record, or for all types that are not records
    /// if `record` is empty, and their rows.
    pub fn impls(&self, trait_path: &str, record: &str) -> Result<Vec<(usize, ImplItem)>, Error> {
        let is_same = |item: &ImplItem| {
            let self_ty = item.args.first().ok_or(Error::Table)?;
            let is_record = match self.tables.tys.get(self_ty.index())? {
                Ty::Record { path, .. } => self.is_path(path, record)?,
                _ => record.is_empty(),
            };
            Ok(is_record && self.is_path(item.trait_path, trait_path)?)
        };
        self.impls
            .find(&impl_key(trait_path, record), is_same)
            .collect()
    }

    /// The name of each method and constant of a trait, and the row of the trait.
    pub fn members(&self) -> impl Iterator<Item = Result<(&'a str, usize), Error>> {
        (0..self.members.len() / 2).map(|index| {
            let name = self.members.get(2 * index).ok_or(Error::Table)?;
            let row = self.members.get(2 * index + 1).ok_or(Error::Table)?;
            Ok((self.tables.name(NameId(name))?, row as usize))
        })
    }

    /// The kind and the row of each item with a `#[lang]` marker.
    pub fn lang_items(&self) -> impl Iterator<Item = Result<(DefKind, usize), Error>> {
        (0..self.lang_items.len() / 2).map(|index| {
            let kind = self.lang_items.get(2 * index).ok_or(Error::Table)?;
            let kind = LANG_KINDS.get(kind as usize).ok_or(Error::Table)?;
            let row = self.lang_items.get(2 * index + 1).ok_or(Error::Table)?;
            Ok((*kind, row as usize))
        })
    }

    /// Whether the path at `id` has this text. The comparison starts at the last
    /// segment and does not make the text of the path.
    fn is_path(&self, mut id: PathId, text: &str) -> Result<bool, Error> {
        let mut rest = text;
        loop {
            let path = self.tables.path(id)?;
            let Some(front) = rest.strip_suffix(self.tables.name(path.last)?) else {
                return Ok(false);
            };
            let Some(parent) = path.parent else {
                return Ok(front.is_empty());
            };
            let Some(front) = front.strip_suffix("::") else {
                return Ok(false);
            };
            (id, rest) = (parent, front);
        }
    }
}

/// An interface that a different package uses. It is for one session, which takes
/// the bodies of a text interface.
pub struct Loaded<'a> {
    /// The items of a text interface. For a binary interface, only the parts that
    /// are not items.
    program: Program,
    source: Source<'a>,
}

enum Source<'a> {
    /// The parser made all items. These are their rows by path, and the rows of
    /// the impls by [`impl_key`].
    Text {
        items: FxHashMap<(DefKind, String), usize>,
        impls: FxHashMap<String, Vec<usize>>,
        /// Each body until its first use, because the session makes its own form
        /// of it.
        bodies: Vec<Cell<Option<FuncBody>>>,
    },
    /// The items and the entries of the tables stay in the file.
    Binary(Box<Interface<'a>>),
}

/// One item of an interface.
#[derive(Clone, Copy)]
pub enum ItemRef<'i> {
    Record(&'i Record),
    Trait(&'i TraitItem),
    Function(&'i Func),
}

impl<'i> ItemRef<'i> {
    pub fn kind(self) -> DefKind {
        match self {
            Self::Record(_) => DefKind::Record,
            Self::Trait(_) => DefKind::Trait,
            Self::Function(_) => DefKind::Function,
        }
    }

    pub fn path(self) -> PathId {
        match self {
            Self::Record(item) => item.path,
            Self::Trait(item) => item.path,
            Self::Function(item) => item.path,
        }
    }

    /// The name in the `#[lang]` marker.
    pub fn lang(self) -> Option<&'i str> {
        match self {
            Self::Record(item) => item.lang.as_deref(),
            Self::Trait(item) => item.lang.as_deref(),
            Self::Function(item) => item.lang.as_deref(),
        }
    }
}

/// An item that a reader decoded from a file.
pub enum DecodedItem {
    Record(Record),
    Trait(TraitItem),
    Function(Func),
}

impl DecodedItem {
    pub fn as_ref(&self) -> ItemRef<'_> {
        match self {
            Self::Record(item) => ItemRef::Record(item),
            Self::Trait(item) => ItemRef::Trait(item),
            Self::Function(item) => ItemRef::Function(item),
        }
    }
}

impl<'a> Loaded<'a> {
    pub fn from_text(text: &str) -> Result<Self, String> {
        Self::from_program(parse_raw(text)?)
    }

    pub fn from_program(mut program: Program) -> Result<Self, String> {
        let tables = &program.tables;
        let records = program.records.iter().map(ItemRef::Record).enumerate();
        let traits = program.traits.iter().map(ItemRef::Trait).enumerate();
        let funcs = program.funcs.iter().map(ItemRef::Function).enumerate();
        let items = records.chain(traits).chain(funcs);
        let items = items
            .map(|(row, item)| Ok(((item.kind(), tables.path(item.path())?), row)))
            .collect::<Result<_, String>>()?;
        let mut impls: FxHashMap<String, Vec<usize>> = FxHashMap::default();
        for (row, item) in program.impls.iter().enumerate() {
            let record = impl_record(tables, item)?.map(|path| tables.path(path));
            let record = record.transpose()?.unwrap_or_default();
            let key = impl_key(&tables.path(item.trait_path)?, &record);
            impls.entry(key).or_default().push(row);
        }
        let bodies = std::mem::take(&mut program.bodies).into_iter();
        let bodies = bodies.map(|body| Cell::new(Some(body))).collect();
        let source = Source::Text {
            items,
            impls,
            bodies,
        };
        Self::new(program, source)
    }

    pub fn from_binary(header: Option<InterfaceHeader>, body: &'a [u8]) -> Result<Self, String> {
        let load = || {
            let interface = Interface::new(body)?;
            Ok((interface.rest()?, Box::new(interface)))
        };
        let (mut program, interface) = load().map_err(|error: Error| error.to_string())?;
        program.header = header;
        Self::new(program, Source::Binary(interface))
    }

    fn new(program: Program, source: Source<'a>) -> Result<Self, String> {
        program.check_files()?;
        Ok(Self { program, source })
    }

    pub fn header(&self) -> Option<&InterfaceHeader> {
        self.program.header.as_ref()
    }

    /// The names of the source files.
    pub fn files(&self) -> impl ExactSizeIterator<Item = &str> {
        self.program.files.iter().map(|file| file.name.as_str())
    }

    pub fn strings(&self) -> Vec<(StringToken, String)> {
        self.program.tables.string_literals()
    }

    pub fn ffi_preludes(&self) -> &[FfiPrelude] {
        &self.program.ffi_preludes
    }

    /// Whether the items stay in the file until a session needs them.
    pub fn is_on_demand(&self) -> bool {
        matches!(self.source, Source::Binary(_))
    }

    /// The number of the items of a kind.
    pub fn count(&self, kind: DefKind) -> usize {
        match (&self.source, kind) {
            (Source::Binary(file), DefKind::Record) => file.records.values.len(),
            (Source::Binary(file), DefKind::Trait) => file.traits.values.len(),
            (Source::Binary(file), DefKind::Function) => file.funcs.values.len(),
            (Source::Text { .. }, DefKind::Record) => self.program.records.len(),
            (Source::Text { .. }, DefKind::Trait) => self.program.traits.len(),
            (Source::Text { .. }, DefKind::Function) => self.program.funcs.len(),
        }
    }

    /// The item in a row that [`Self::decode`] or [`Self::find`] gave without an
    /// item of its own.
    pub fn item(&self, kind: DefKind, row: usize) -> Option<ItemRef<'_>> {
        match kind {
            DefKind::Record => self.program.records.get(row).map(ItemRef::Record),
            DefKind::Trait => self.program.traits.get(row).map(ItemRef::Trait),
            DefKind::Function => self.program.funcs.get(row).map(ItemRef::Function),
        }
    }

    /// Read the item in a row from the file. `None` for a text interface.
    pub fn decode(&self, kind: DefKind, row: usize) -> Result<Option<DecodedItem>, String> {
        let Source::Binary(file) = &self.source else {
            return Ok(None);
        };
        let item = match kind {
            DefKind::Record => file.records.values.get(row).map(DecodedItem::Record),
            DefKind::Trait => file.traits.values.get(row).map(DecodedItem::Trait),
            DefKind::Function => file.funcs.values.get(row).map(DecodedItem::Function),
        };
        item.map(Some).map_err(|error| error.to_string())
    }

    /// The row of the item with this path, and the item as [`Self::decode`] gives
    /// it.
    pub fn find(
        &self,
        kind: DefKind,
        path: &str,
    ) -> Result<Option<(usize, Option<DecodedItem>)>, String> {
        let file = match &self.source {
            Source::Text { items, .. } => {
                let row = items.get(&(kind, path.to_owned()));
                return Ok(row.map(|&row| (row, None)));
            }
            Source::Binary(file) => file,
        };
        let item = match kind {
            DefKind::Record => (file.record(path))
                .map(|found| found.map(|(row, item)| (row, DecodedItem::Record(item)))),
            DefKind::Trait => (file.trait_item(path))
                .map(|found| found.map(|(row, item)| (row, DecodedItem::Trait(item)))),
            DefKind::Function => (file.func(path))
                .map(|found| found.map(|(row, item)| (row, DecodedItem::Function(item)))),
        };
        let item = item.map_err(|error| error.to_string())?;
        Ok(item.map(|(row, item)| (row, Some(item))))
    }

    /// The trait and the record of each impl. The record is `None` for an impl for
    /// a different type.
    pub fn impl_heads(
        &self,
    ) -> impl Iterator<Item = Result<(PathId, Option<PathId>), String>> + '_ {
        let count = match &self.source {
            Source::Text { .. } => self.program.impls.len(),
            Source::Binary(file) => file.impls.values.len(),
        };
        (0..count).map(|row| {
            let item = match &self.source {
                Source::Text { .. } => Cow::Borrowed(&self.program.impls[row]),
                Source::Binary(file) => {
                    let item = file.impls.values.get(row);
                    Cow::Owned(item.map_err(|error| error.to_string())?)
                }
            };
            Ok((item.trait_path, impl_record(self, &item)?))
        })
    }

    /// The impls of a trait for a record, or for all types that are not records
    /// if `record` is empty, and their rows.
    pub fn find_impls(
        &self,
        trait_path: &str,
        record: &str,
    ) -> Result<Vec<(usize, Cow<'_, ImplItem>)>, String> {
        match &self.source {
            Source::Text { impls, .. } => {
                let rows = impls.get(&impl_key(trait_path, record));
                let rows = rows.into_iter().flatten();
                Ok(rows
                    .map(|&row| (row, Cow::Borrowed(&self.program.impls[row])))
                    .collect())
            }
            Source::Binary(file) => {
                let impls = file.impls(trait_path, record);
                let impls = impls.map_err(|error| error.to_string())?.into_iter();
                Ok(impls.map(|(row, item)| (row, Cow::Owned(item))).collect())
            }
        }
    }

    /// The body of a function. Use this one time for each body: a text interface
    /// does not keep it.
    pub fn take_body(&self, id: BodyId) -> Result<FuncBody, String> {
        match &self.source {
            Source::Text { bodies, .. } => {
                let body = bodies.get(id.0 as usize).and_then(Cell::take);
                body.ok_or_else(|| format!("body {} is not in the file", id.0))
            }
            Source::Binary(file) => file.body(id).map_err(|error| error.to_string()),
        }
    }

    /// The name of each method and constant of a trait, and the row of the trait.
    pub fn members(&self) -> Result<Vec<(&str, usize)>, String> {
        match &self.source {
            Source::Text { .. } => {
                let traits = self.program.traits.iter().enumerate();
                let members =
                    traits.flat_map(|(row, item)| member_names(item).map(move |name| (name, row)));
                members
                    .map(|(name, row)| Ok((self.program.tables.name(name)?, row)))
                    .collect()
            }
            Source::Binary(file) => {
                let members: Result<_, _> = file.members().collect();
                members.map_err(|error| error.to_string())
            }
        }
    }

    /// The kind and the row of each item with a `#[lang]` marker.
    pub fn lang_items(&self) -> Result<Vec<(DefKind, usize)>, String> {
        match &self.source {
            Source::Text { .. } => Ok(lang_items(&self.program)
                .map(|(kind, row)| (LANG_KINDS[kind as usize], row as usize))
                .collect()),
            Source::Binary(file) => {
                let items: Result<_, _> = file.lang_items().collect();
                items.map_err(|error| error.to_string())
            }
        }
    }
}

impl Entries for Loaded<'_> {
    type Ty = Ty;

    fn name(&self, id: NameId) -> Result<&str, String> {
        match &self.source {
            Source::Text { .. } => self.program.tables.name(id),
            Source::Binary(file) => file.tables.name(id).map_err(|error| error.to_string()),
        }
    }

    fn path_entry(&self, id: PathId) -> Result<Path, String> {
        match &self.source {
            Source::Text { .. } => self.program.tables.path_entry(id),
            Source::Binary(file) => file.tables.path(id).map_err(|error| error.to_string()),
        }
    }

    fn ty(&self, id: TyId) -> Result<Cow<'_, Ty>, String> {
        match &self.source {
            Source::Text { .. } => self.program.tables.ty(id),
            Source::Binary(file) => {
                let ty = file.tables.tys.get(id.index()).map(Cow::Owned);
                ty.map_err(|error| error.to_string())
            }
        }
    }

    fn token(&self, id: TokenId) -> Result<StringToken, String> {
        self.program.tables.token(id)
    }

    fn lens(&self) -> Lens {
        match &self.source {
            Source::Text { .. } => self.program.tables.lens(),
            Source::Binary(file) => file.tables.lens(),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::semi::hir::build::parse_raw;

    const TEXT: &str = r#"interface 1 package "demo" producer "test";
[shared] struct #demo::Point { "x": i64 };
[value] struct #demo::Box<$4 (T)> ($4);
#[lang("partial_eq")] pub trait #demo::Show<$0 (Self)> { const LIMIT : i64; fn show($0) -> i64; fn map<$7 (U)>($0, $7) -> $7; }
impl #demo::Show::<[rigid] #demo::Point> { #demo::Show::Point::show }
impl<$2 (T)> #demo::Show::<#demo::Box::<$2>> { #demo::Show::Box::show }
impl #demo::Show::<i64> { #demo::Show::i64::show }
impl #demo::Show::<bool> { #demo::Show::bool::show }
fn #demo::Show::Point::show(v0 (self): [rigid] #demo::Point) -> i64;
pub fn #demo::Point() -> i64;
pub fn #demo::first<$5 (A), $6 (B)>(v0 (a): $5, v1 (b): $6) -> $5 { v0 : $5 }
pub fn #demo::second<$8 (A), $9 (B)>(v0 (a): $8, v1 (b): $9) -> $9 { v1 : $9 }
"#;

    #[test]
    fn a_reader_finds_each_item() {
        let program = parse_raw(TEXT).unwrap();
        let bytes = write(&program).unwrap();
        let interface = Interface::new(&bytes).unwrap();

        // A record and a function can have the same path.
        assert!(interface.record("demo::Point").unwrap().is_some());
        let (_, point) = interface.func("demo::Point").unwrap().unwrap();
        assert!(point.is_pub && point.body.is_none());
        assert!(interface.trait_item("demo::Point").unwrap().is_none());

        let (_, show) = interface.trait_item("demo::Show").unwrap().unwrap();
        assert_eq!(show.methods.len(), 2);
        let count = |record| interface.impls("demo::Show", record).unwrap().len();
        assert_eq!(
            (count("demo::Point"), count("demo::Box"), count("")),
            (1, 1, 2)
        );
        assert_eq!((count("demo::Other"), count("Box")), (0, 0));

        let members: Result<Vec<_>, _> = interface.members().collect();
        assert_eq!(members.unwrap(), [("show", 0), ("map", 0), ("LIMIT", 0)]);

        let lang_items: Result<Vec<_>, _> = interface.lang_items().collect();
        assert_eq!(lang_items.unwrap(), [(DefKind::Trait, 0)]);

        for path in [
            "demo",
            "first",
            "demo::firs",
            "demo::first::x",
            "::first",
            "",
        ] {
            assert!(interface.func(path).unwrap().is_none(), "{path}");
        }
        let (row, first) = interface.func("demo::first").unwrap().unwrap();
        assert_eq!(program.funcs[row].path, first.path);
        let body = interface.body(first.body.unwrap()).unwrap();
        assert!(matches!(body, FuncBody::Expr(expr) if expr.ty == first.ret));
    }

    /// The two functions have different numbers in the text, but the types of the
    /// two are the same entries of the table.
    #[test]
    fn a_type_parameter_is_a_position() {
        let program = parse_raw(TEXT).unwrap();
        let params = |path: &str| {
            let is_path = |func: &&Func| program.tables.path(func.path).as_deref() == Ok(path);
            let func = program.funcs.iter().find(is_path).unwrap();
            func.params.iter().map(|param| param.ty).collect::<Vec<_>>()
        };
        assert_eq!(params("demo::first"), params("demo::second"));
    }
}
