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

use std::cell::Cell;

use serde::Serialize;
use serde::de::DeserializeOwned;

use crate::ir_binary::table::{HashIndex, Numbers, ProgramTables, Values};
use crate::ir_binary::{Error, from_bytes, to_bytes};
use crate::ir_table::{NameId, PathId, Tables};
use crate::semi::resolve::DefKind;

use super::VarId;
use super::build::{Parsed, build_declarations, parse_raw};
use super::raw::{
    BodyId, Func, FuncBody, ImplItem, InterfaceHeader, Program, Record, TraitItem, Ty,
};
use crate::semi::ty::TyCtxt;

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
        let self_ty = item.args.first();
        let record = match self_ty.and_then(|ty| tables.tys.get(ty.index())) {
            Some(Ty::Record { path, .. }) => tables.path(*path)?,
            _ => String::new(),
        };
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

    /// The items with this key. `is_same` compares the key of an item.
    fn find(
        &self,
        key: &str,
        is_same: impl Fn(&T) -> Result<bool, Error>,
    ) -> impl Iterator<Item = Result<T, Error>> {
        self.index.find(key).filter_map(move |row| {
            let item = match self.values.get(row) {
                Ok(item) => item,
                Err(error) => return Some(Err(error)),
            };
            is_same(&item).map(|same| same.then_some(item)).transpose()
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
        let bodies = self.bodies.all()?;
        Ok(Program {
            bodies,
            ..self.declarations()?
        })
    }

    /// Decode all but the bodies of the functions.
    fn declarations(&self) -> Result<Program, Error> {
        let rest: Program = from_bytes(self.rest)?;
        Ok(Program {
            tables: self.tables.decode(rest.tables.strings)?,
            records: self.records.values.all()?,
            funcs: self.funcs.values.all()?,
            bodies: Vec::new(),
            traits: self.traits.values.all()?,
            impls: self.impls.values.all()?,
            ..rest
        })
    }

    pub fn record(&self, path: &str) -> Result<Option<Record>, Error> {
        self.records
            .find(path, |record| self.is_path(record.path, path))
            .next()
            .transpose()
    }

    pub fn trait_item(&self, path: &str) -> Result<Option<TraitItem>, Error> {
        self.traits
            .find(path, |item| self.is_path(item.path, path))
            .next()
            .transpose()
    }

    /// The signature of a function.
    pub fn func(&self, path: &str) -> Result<Option<Func>, Error> {
        self.funcs
            .find(path, |func| self.is_path(func.path, path))
            .next()
            .transpose()
    }

    pub fn body(&self, id: BodyId) -> Result<FuncBody, Error> {
        self.bodies.get(id.0 as usize)
    }

    /// The impls of a trait for a record, or for all types that are not records
    /// if `record` is empty.
    pub fn impls(&self, trait_path: &str, record: &str) -> Result<Vec<ImplItem>, Error> {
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
pub struct Loaded<'a, 'tcx> {
    /// The declarations. No function has a body here.
    pub parsed: Parsed<'tcx>,
    pub functions: Functions<'a>,
}

impl<'a, 'tcx> Loaded<'a, 'tcx> {
    pub fn from_text(tcx: &TyCtxt<'tcx>, text: &str) -> Result<Self, String> {
        let mut program = parse_raw(text)?;
        let bodies = std::mem::take(&mut program.bodies).into_iter();
        let bodies = Bodies::Decoded(bodies.map(|body| Cell::new(Some(body))).collect());
        Self::new(tcx, program, bodies)
    }

    /// The bodies of the functions stay in the file until they are necessary.
    pub fn from_binary(
        tcx: &TyCtxt<'tcx>,
        header: Option<InterfaceHeader>,
        body: &'a [u8],
    ) -> Result<Self, String> {
        let load = || {
            let interface = Interface::new(body)?;
            Ok((interface.declarations()?, interface))
        };
        let (mut program, interface) = load().map_err(|error: Error| error.to_string())?;
        program.header = header;
        Self::new(tcx, program, Bodies::InFile(Box::new(interface)))
    }

    fn new(tcx: &TyCtxt<'tcx>, program: Program, bodies: Bodies<'a>) -> Result<Self, String> {
        Ok(Self {
            parsed: build_declarations(tcx, &program)?,
            functions: Functions {
                tables: program.tables,
                signatures: program.funcs,
                bodies,
            },
        })
    }
}

/// The functions of an interface.
pub struct Functions<'a> {
    pub tables: Tables<Ty>,
    signatures: Vec<Func>,
    bodies: Bodies<'a>,
}

enum Bodies<'a> {
    /// Each body until its first use, because the session makes its own form of it.
    Decoded(Vec<Cell<Option<FuncBody>>>),
    InFile(Box<Interface<'a>>),
}

impl Functions<'_> {
    /// Whether each body must be read from the file.
    pub fn is_on_demand(&self) -> bool {
        matches!(self.bodies, Bodies::InFile(_))
    }

    /// The variables of the parameters and the body of the function at `row`. A
    /// prototype has no body. Use this one time for each function: a text interface
    /// does not keep the body.
    pub fn take(
        &self,
        row: usize,
    ) -> Result<(impl Iterator<Item = VarId>, Option<FuncBody>), String> {
        let func = &self.signatures[row];
        let body = match (func.body, &self.bodies) {
            (None, _) => None,
            (Some(BodyId(id)), Bodies::Decoded(bodies)) => {
                let body = bodies.get(id as usize).and_then(Cell::take);
                Some(body.ok_or_else(|| format!("body {id} is not in the file"))?)
            }
            (Some(id), Bodies::InFile(interface)) => {
                Some(interface.body(id).map_err(|error| error.to_string())?)
            }
        };
        Ok((func.params.iter().map(|param| VarId(param.var)), body))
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
        let point = interface.func("demo::Point").unwrap().unwrap();
        assert!(point.is_pub && point.body.is_none());
        assert!(interface.trait_item("demo::Point").unwrap().is_none());

        let show = interface.trait_item("demo::Show").unwrap().unwrap();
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
        let first = interface.func("demo::first").unwrap().unwrap();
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
