//! The tables of an IR dump.
//!
//! A dump uses the same names, types and string tokens many times. The parsed
//! trees ([`crate::semi::hir::raw`], [`crate::full::mir::raw`]) keep each of
//! them in a table and refer to it by its position.

use std::hash::Hash;

use indexmap::{IndexMap, IndexSet};
use rustc_hash::FxBuildHasher;
use serde::{Deserialize, Serialize};

use crate::utils::string::StringToken;

/// The position of a name in [`Tables::names`]: a path, a symbol or an
/// identifier.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct NameId(u32);

/// The position of a type in [`Tables::tys`].
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct TyId(u32);

/// The position of a string literal in [`Tables::strings`].
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct TokenId(u32);

impl NameId {
    pub fn index(self) -> usize {
        self.0 as usize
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

/// The tables of one dump. `T` is its raw type.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct Tables<T> {
    pub names: Vec<String>,
    /// An entry refers only to entries before it.
    pub tys: Vec<T>,
    pub strings: Vec<StringLiteral>,
}

impl<T> Tables<T> {
    pub fn name(&self, id: NameId) -> Result<&str, String> {
        self.names
            .get(id.index())
            .map(String::as_str)
            .ok_or_else(|| format!("name {} is not in the table", id.0))
    }

    pub fn token(&self, id: TokenId) -> Result<StringToken, String> {
        self.strings
            .get(id.0 as usize)
            .map(|string| string.token)
            .ok_or_else(|| format!("string literal {} is not in the table", id.0))
    }

    /// The tokens and the texts of the string literals, sorted by token.
    pub fn string_literals(&self) -> Vec<(StringToken, String)> {
        let strings = self.strings.iter();
        let mut strings: Vec<_> = strings.map(|s| (s.token, s.text.clone())).collect();
        strings.sort_by_key(|(token, _)| token.words());
        strings
    }
}

/// What a builder made from the names of a table. It makes each value at the
/// first use of the name.
pub struct PerName<T>(Vec<Option<T>>);

impl<T: Copy> PerName<T> {
    pub fn new<U>(tables: &Tables<U>) -> Self {
        Self(vec![None; tables.names.len()])
    }

    pub fn get(&self, name: NameId) -> Option<T> {
        self.0.get(name.index()).copied().flatten()
    }

    /// Does nothing for a name that is not in the table.
    pub fn set(&mut self, name: NameId, value: T) {
        if let Some(slot) = self.0.get_mut(name.index()) {
            *slot = Some(value);
        }
    }
}

/// Collects [`Tables`] during a parse. An equal value gets the same position.
pub struct TableBuilder<T> {
    names: IndexSet<String, FxBuildHasher>,
    tys: IndexSet<T, FxBuildHasher>,
    strings: IndexMap<StringToken, Option<String>, FxBuildHasher>,
}

impl<T> Default for TableBuilder<T> {
    fn default() -> Self {
        Self {
            names: IndexSet::default(),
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

    /// The name of a path, with its segments joined by `::`.
    pub fn path(&mut self, first: &str, rest: &[&str]) -> NameId {
        if rest.is_empty() {
            return self.name(first);
        }
        let mut path = first.to_owned();
        for segment in rest {
            path.push_str("::");
            path.push_str(segment);
        }
        self.name(&path)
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
            tys: self.tys.into_iter().collect(),
        })
    }
}

fn position(index: usize) -> u32 {
    u32::try_from(index).expect("a dump has less than 2^32 entries in a table")
}
