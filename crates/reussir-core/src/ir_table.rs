//! The tables of an IR dump.
//!
//! A dump uses the same names, types and string tokens many times. The parsed
//! trees ([`crate::semi::hir::raw`], [`crate::full::mir::raw`]) keep each of
//! them in a table and refer to it by its position.

use std::borrow::Cow;
use std::hash::Hash;
use std::marker::PhantomData;

use indexmap::{IndexMap, IndexSet};
use rustc_hash::FxBuildHasher;
use serde::{Deserialize, Serialize};
use smallvec::SmallVec;

use crate::utils::string::StringToken;

/// The position of a name in [`Tables::names`]: an identifier or a symbol.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct NameId(pub(crate) u32);

/// The position of a qualified path in [`Tables::paths`].
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct PathId(pub(crate) u32);

/// The position of a type in [`Tables::tys`].
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct TyId(pub(crate) u32);

/// The position of a string literal in [`Tables::strings`].
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct TokenId(u32);

impl From<NameId> for usize {
    fn from(id: NameId) -> usize {
        id.0 as usize
    }
}

impl From<PathId> for usize {
    fn from(id: PathId) -> usize {
        id.0 as usize
    }
}

impl TyId {
    pub fn index(self) -> usize {
        self.0 as usize
    }
}

/// A string literal. Its token is the hash of its text, and the serialized form
/// is only the text.
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
#[serde(from = "String", into = "String")]
pub struct StringLiteral {
    pub token: StringToken,
    pub text: String,
}

impl From<String> for StringLiteral {
    fn from(text: String) -> Self {
        let token = StringToken::from_text(&text);
        Self { token, text }
    }
}

impl From<StringLiteral> for String {
    fn from(literal: StringLiteral) -> Self {
        literal.text
    }
}

/// A qualified path: the path before its last segment, and that segment.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct Path {
    /// An entry before this one.
    pub parent: Option<PathId>,
    pub last: NameId,
}

/// One value for each segment of a path.
pub type Segments<T> = SmallVec<[T; 8]>;

/// The tables of one dump. `T` is its raw type. The serialized form is only the
/// strings, because a file has the others as [`ProgramTables`].
///
/// [`ProgramTables`]: crate::ir_binary::table::ProgramTables
#[derive(Clone, Debug, Serialize, Deserialize)]
#[serde(bound = "")]
pub struct Tables<T> {
    #[serde(skip)]
    pub names: Vec<String>,
    #[serde(skip)]
    pub paths: Vec<Path>,
    /// An entry refers only to entries before it.
    #[serde(skip)]
    pub tys: Vec<T>,
    pub strings: Vec<StringLiteral>,
}

/// Tables that give one entry at a time.
pub trait Entries {
    type Ty: Clone;

    fn name(&self, id: NameId) -> Result<&str, String>;
    fn path_entry(&self, id: PathId) -> Result<Path, String>;
    fn ty(&self, id: TyId) -> Result<Cow<'_, Self::Ty>, String>;
    fn token(&self, id: TokenId) -> Result<StringToken, String>;
    /// The numbers of entries.
    fn lens(&self) -> Lens;

    /// Call `visit` with each segment of a path, from the first to the last.
    fn visit_segments(
        &self,
        id: PathId,
        mut visit: impl FnMut(NameId) -> Result<(), String>,
    ) -> Result<(), String> {
        let mut segments = Segments::new();
        let mut rest = Some(id);
        while let Some(id) = rest {
            let path = self.path_entry(id)?;
            if path.parent.is_some_and(|parent| parent.0 >= id.0) {
                return Err(missing_path(id));
            }
            segments.push(path.last);
            rest = path.parent;
        }
        segments
            .iter()
            .rev()
            .try_for_each(|&segment| visit(segment))
    }

    /// The text of a path, with `::` between its segments.
    fn path(&self, id: PathId) -> Result<String, String> {
        let mut text = String::with_capacity(48);
        self.visit_segments(id, |segment| {
            if !text.is_empty() {
                text.push_str("::");
            }
            text.push_str(self.name(segment)?);
            Ok(())
        })?;
        Ok(text)
    }
}

#[derive(Clone, Copy, Debug)]
pub struct Lens {
    pub names: usize,
    pub paths: usize,
    pub tys: usize,
}

fn missing_path(id: PathId) -> String {
    format!("path {} is not in the table or comes after its use", id.0)
}

impl<T> Tables<T> {
    /// The tokens and the texts of the string literals, sorted by token.
    pub fn string_literals(&self) -> Vec<(StringToken, String)> {
        let strings = self.strings.iter();
        let mut strings: Vec<_> = strings.map(|s| (s.token, s.text.clone())).collect();
        strings.sort_by_key(|(token, _)| token.words());
        strings
    }
}

impl<T: Clone> Entries for Tables<T> {
    type Ty = T;

    fn name(&self, id: NameId) -> Result<&str, String> {
        self.names
            .get(usize::from(id))
            .map(String::as_str)
            .ok_or_else(|| format!("name {} is not in the table", id.0))
    }

    fn path_entry(&self, id: PathId) -> Result<Path, String> {
        let path = self.paths.get(usize::from(id)).copied();
        path.ok_or_else(|| missing_path(id))
    }

    fn ty(&self, id: TyId) -> Result<Cow<'_, T>, String> {
        let ty = self.tys.get(id.index()).map(Cow::Borrowed);
        ty.ok_or_else(|| format!("type {} is not in the table", id.0))
    }

    fn token(&self, id: TokenId) -> Result<StringToken, String> {
        self.strings
            .get(id.0 as usize)
            .map(|string| string.token)
            .ok_or_else(|| format!("string literal {} is not in the table", id.0))
    }

    fn lens(&self) -> Lens {
        Lens {
            names: self.names.len(),
            paths: self.paths.len(),
            tys: self.tys.len(),
        }
    }
}

/// What a builder made from the entries of a table with the position type `I`.
/// It makes each value at the first use of the entry.
pub struct PerEntry<I, T>(Vec<Option<T>>, PhantomData<I>);

impl<I: Into<usize>, T: Copy> PerEntry<I, T> {
    /// `len` is the number of entries of the table.
    pub fn new(len: usize) -> Self {
        Self(vec![None; len], PhantomData)
    }

    pub fn get(&self, id: I) -> Option<T> {
        self.0.get(id.into()).copied().flatten()
    }

    /// Does nothing for a position that is not in the table.
    pub fn set(&mut self, id: I, value: T) {
        if let Some(slot) = self.0.get_mut(id.into()) {
            *slot = Some(value);
        }
    }
}

/// Collects [`Tables`] during a parse. An equal value gets the same position.
pub struct TableBuilder<T> {
    names: IndexSet<String, FxBuildHasher>,
    paths: IndexSet<Path, FxBuildHasher>,
    tys: IndexSet<T, FxBuildHasher>,
    strings: IndexMap<StringToken, Option<String>, FxBuildHasher>,
}

impl<T> Default for TableBuilder<T> {
    fn default() -> Self {
        Self {
            names: IndexSet::default(),
            paths: IndexSet::default(),
            tys: IndexSet::default(),
            strings: IndexMap::default(),
        }
    }
}

impl<T: Hash + Eq> TableBuilder<T> {
    pub fn name(&mut self, name: &str) -> NameId {
        let index = match self.names.get_index_of(name) {
            Some(index) => index,
            None => self.names.insert_full(name.to_owned()).0,
        };
        NameId(position(index))
    }

    pub fn path(&mut self, first: &str, rest: &[&str]) -> PathId {
        let first = self.segment(None, first);
        rest.iter()
            .fold(first, |parent, segment| self.segment(Some(parent), segment))
    }

    fn segment(&mut self, parent: Option<PathId>, last: &str) -> PathId {
        let last = self.name(last);
        PathId(position(self.paths.insert_full(Path { parent, last }).0))
    }

    pub fn ty(&mut self, ty: T) -> TyId {
        TyId(position(self.tys.insert_full(ty).0))
    }

    /// The type that [`Self::ty`] put at `id`.
    pub fn entry(&self, id: TyId) -> &T {
        &self.tys[id.index()]
    }

    /// The string literal with this token. [`Self::set_text`] gives its text.
    pub fn token(&mut self, words: [u64; 4]) -> TokenId {
        let entry = self.strings.entry(StringToken::from_words(words));
        let id = TokenId(position(entry.index()));
        entry.or_default();
        id
    }

    pub fn set_text(&mut self, id: TokenId, text: String) {
        self.strings[id.0 as usize] = Some(text);
    }

    /// A string literal without a text is an error, and also a token that does
    /// not match the text.
    pub fn finish(self) -> Result<Tables<T>, String> {
        let strings = self.strings.into_iter().map(|(token, text)| {
            let words = token.words();
            match text {
                Some(text) if token == StringToken::from_text(&text) => {
                    Ok(StringLiteral { token, text })
                }
                Some(text) => Err(format!(
                    "string literal token {words:?} does not match payload {text:?}"
                )),
                None => Err(format!("string literal token {words:?} has no payload")),
            }
        });
        Ok(Tables {
            strings: strings.collect::<Result<_, _>>()?,
            names: self.names.into_iter().collect(),
            paths: self.paths.into_iter().collect(),
            tys: self.tys.into_iter().collect(),
        })
    }
}

pub(crate) fn position(index: usize) -> u32 {
    u32::try_from(index).expect("a dump has less than 2^32 entries in a table")
}
