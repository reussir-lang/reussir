//! Tables that a reader uses in place.
//!
//! A reader can get one entry and does not decode the entries before it.

use std::iter;
use std::marker::PhantomData;

use serde::Serialize;
use serde::de::DeserializeOwned;
use xxhash_rust::xxh3::xxh3_64;

use super::{Error, from_bytes, take, to_bytes};
use crate::ir_table::{Lens, NameId, Path, PathId, StringLiteral, Tables};

/// Numbers with one width: the smallest one, from 1 to 4 bytes, that holds the
/// largest number.
///
/// The form is the width, the count and the numbers. All are little-endian.
#[derive(Clone, Copy)]
pub struct Numbers<'a> {
    width: usize,
    bytes: &'a [u8],
}

impl<'a> Numbers<'a> {
    pub fn write(out: &mut Vec<u8>, numbers: &[u32]) {
        let largest = numbers.iter().max().copied().unwrap_or(0);
        let width = (4 - largest.leading_zeros() as usize / 8).max(1);
        out.push(width as u8);
        out.extend(small(numbers.len()).to_le_bytes());
        for number in numbers {
            out.extend(&number.to_le_bytes()[..width]);
        }
    }

    /// Read the numbers at the start of `input`, and move `input` after them.
    pub fn read(input: &mut &'a [u8]) -> Result<Self, Error> {
        let [width] = take(input)?;
        let count = u32::from_le_bytes(take(input)?);
        let width = usize::from(width);
        if !(1..=4).contains(&width) {
            return Err(Error::Table);
        }
        let bytes = (count as usize)
            .checked_mul(width)
            .and_then(|len| input.split_off(..len))
            .ok_or(Error::Table)?;
        Ok(Self { width, bytes })
    }

    pub fn len(self) -> usize {
        self.bytes.len() / self.width
    }

    pub fn is_empty(self) -> bool {
        self.bytes.is_empty()
    }

    pub fn get(self, index: usize) -> Option<u32> {
        match self.width {
            1 => self.number::<1>(index),
            2 => self.number::<2>(index),
            3 => self.number::<3>(index),
            _ => self.number::<4>(index),
        }
    }

    fn number<const WIDTH: usize>(self, index: usize) -> Option<u32> {
        let start = index.checked_mul(WIDTH)?;
        let number = self.bytes.get(start..)?.first_chunk::<WIDTH>()?;
        let mut word = [0; 4];
        word[..WIDTH].copy_from_slice(number);
        Some(u32::from_le_bytes(word))
    }
}

/// Entries of different lengths. The form is the end of each entry, then the
/// entries.
#[derive(Clone, Copy)]
pub struct Table<'a> {
    ends: Numbers<'a>,
    bytes: &'a [u8],
}

impl<'a> Table<'a> {
    pub fn write<T: AsRef<[u8]>>(out: &mut Vec<u8>, entries: &[T]) {
        let ends: Vec<u32> = entries
            .iter()
            .scan(0, |end, entry| {
                *end += entry.as_ref().len();
                Some(small(*end))
            })
            .collect();
        Numbers::write(out, &ends);
        for entry in entries {
            out.extend(entry.as_ref());
        }
    }

    /// Read the table at the start of `input`, and move `input` after it.
    pub fn read(input: &mut &'a [u8]) -> Result<Self, Error> {
        let ends = Numbers::read(input)?;
        let len = match ends.len().checked_sub(1) {
            Some(last) => ends.get(last).ok_or(Error::Table)?,
            None => 0,
        };
        let bytes = input.split_off(..len as usize).ok_or(Error::Table)?;
        Ok(Self { ends, bytes })
    }

    pub fn get(self, index: usize) -> Result<&'a [u8], Error> {
        let start = match index.checked_sub(1) {
            Some(previous) => self.ends.get(previous),
            None => Some(0),
        };
        start
            .zip(self.ends.get(index))
            .and_then(|(start, end)| self.bytes.get(start as usize..end as usize))
            .ok_or(Error::Table)
    }

    pub fn iter(self) -> impl Iterator<Item = Result<&'a [u8], Error>> {
        (0..self.ends.len()).map(move |index| self.get(index))
    }
}

/// A table of values that are decoded on use.
pub struct Values<'a, T> {
    entries: Table<'a>,
    value: PhantomData<T>,
}

impl<T: Serialize> Values<'_, T> {
    pub fn write(out: &mut Vec<u8>, values: &[T]) {
        let values: Vec<_> = values.iter().map(to_bytes).collect();
        Table::write(out, &values);
    }
}

impl<'a, T: DeserializeOwned> Values<'a, T> {
    pub fn read(input: &mut &'a [u8]) -> Result<Self, Error> {
        Ok(Self {
            entries: Table::read(input)?,
            value: PhantomData,
        })
    }

    pub(crate) fn len(&self) -> usize {
        self.entries.ends.len()
    }

    pub fn get(&self, row: usize) -> Result<T, Error> {
        from_bytes(self.entries.get(row)?)
    }

    pub fn all(&self) -> Result<Vec<T>, Error> {
        self.entries
            .iter()
            .map(|entry| from_bytes(entry?))
            .collect()
    }
}

/// The names, the paths and the types of a program, with which a body starts.
pub struct ProgramTables<'a, T> {
    names: Table<'a>,
    /// For each path its parent plus one, or zero, and its last segment.
    paths: Numbers<'a>,
    pub tys: Values<'a, T>,
}

impl<T: Serialize> ProgramTables<'_, T> {
    pub fn write(out: &mut Vec<u8>, tables: &Tables<T>) {
        let paths = tables.paths.iter();
        let paths: Vec<u32> = paths
            .flat_map(|path| [path.parent.map_or(0, |parent| parent.0 + 1), path.last.0])
            .collect();
        Table::write(out, &tables.names);
        Numbers::write(out, &paths);
        Values::write(out, &tables.tys);
    }
}

impl<'a, T: DeserializeOwned> ProgramTables<'a, T> {
    /// Read the tables at the start of `input`, and move `input` after them.
    pub fn read(input: &mut &'a [u8]) -> Result<Self, Error> {
        Ok(Self {
            names: Table::read(input)?,
            paths: Numbers::read(input)?,
            tys: Values::read(input)?,
        })
    }

    pub fn lens(&self) -> Lens {
        Lens {
            names: self.names.ends.len(),
            paths: self.paths.len() / 2,
            tys: self.tys.len(),
        }
    }

    /// Decode all entries.
    pub fn decode(&self, strings: Vec<StringLiteral>) -> Result<Tables<T>, Error> {
        let lens = self.lens();
        let names = (0..lens.names).map(|id| Ok(self.name(NameId(id as u32))?.to_owned()));
        let paths = (0..lens.paths).map(|id| self.path(PathId(id as u32)));
        Ok(Tables {
            names: names.collect::<Result<_, Error>>()?,
            paths: paths.collect::<Result<_, _>>()?,
            tys: self.tys.all()?,
            strings,
        })
    }

    pub fn name(&self, id: NameId) -> Result<&'a str, Error> {
        std::str::from_utf8(self.names.get(id.into())?).map_err(|_| Error::Table)
    }

    pub fn path(&self, id: PathId) -> Result<Path, Error> {
        let index = 2 * usize::from(id);
        let parent = self.paths.get(index).ok_or(Error::Table)?;
        let last = self.paths.get(index + 1).ok_or(Error::Table)?;
        Ok(Path {
            parent: parent.checked_sub(1).map(PathId),
            last: NameId(last),
        })
    }
}

/// The rows of a table in the order of the hashes of their keys. The form is the
/// hashes, then the row of each hash.
///
/// Two keys can have the same hash, so a caller must compare the key of each row
/// that it gets.
#[derive(Clone, Copy)]
pub struct HashIndex<'a> {
    hashes: Numbers<'a>,
    rows: Numbers<'a>,
}

impl<'a> HashIndex<'a> {
    /// `keys` are the keys of the rows, in the order of the table.
    pub fn write(out: &mut Vec<u8>, keys: impl IntoIterator<Item = String>) {
        let mut entries: Vec<(u32, u32)> =
            keys.into_iter().map(|key| hash(&key)).zip(0..).collect();
        entries.sort_unstable();
        let (hashes, rows): (Vec<_>, Vec<_>) = entries.into_iter().unzip();
        Numbers::write(out, &hashes);
        Numbers::write(out, &rows);
    }

    /// Read the index at the start of `input`, and move `input` after it.
    pub fn read(input: &mut &'a [u8]) -> Result<Self, Error> {
        let hashes = Numbers::read(input)?;
        let rows = Numbers::read(input)?;
        if hashes.len() != rows.len() {
            return Err(Error::Table);
        }
        Ok(Self { hashes, rows })
    }

    /// The rows that can have this key.
    pub fn find(self, key: &str) -> impl Iterator<Item = usize> + use<'a> {
        let hash = hash(key);
        let mut entry = self.first(hash);
        iter::from_fn(move || {
            let row = self.rows.get(entry)?;
            (self.hashes.get(entry)? == hash).then(|| {
                entry += 1;
                row as usize
            })
        })
    }

    /// The first entry with this hash or a larger one.
    ///
    /// The hashes are uniform, so the search starts at the position that is
    /// proportional to the hash. It doubles its step until the entry is between
    /// `low` and `high`, and then does a binary search.
    fn first(self, hash: u32) -> usize {
        let len = self.hashes.len();
        let is_before = |entry| self.hashes.get(entry).is_some_and(|h| h < hash);
        let guess = ((u64::from(hash) * len as u64) >> u32::BITS) as usize;
        let mut step = 4;
        let (mut low, mut high);
        if is_before(guess) {
            low = guess + 1;
            while is_before(low + step) {
                low += step + 1;
                step *= 2;
            }
            high = len.min(low + step);
        } else {
            high = guess;
            while high > step && !is_before(high - step) {
                high -= step;
                step *= 2;
            }
            low = high.saturating_sub(step);
        }
        while low < high {
            let middle = low.midpoint(high);
            if is_before(middle) {
                low = middle + 1;
            } else {
                high = middle;
            }
        }
        low
    }
}

/// The upper half of xxh3 with 64 bits. It is a part of the file form. It finds
/// an entry and is not a checksum.
fn hash(key: &str) -> u32 {
    (xxh3_64(key.as_bytes()) >> u32::BITS) as u32
}

/// A count or an end in a table.
///
/// # Panics
///
/// If a table has 4 GiB or more.
fn small(number: usize) -> u32 {
    u32::try_from(number).expect("a table is smaller than 4 GiB")
}

#[cfg(test)]
mod tests {
    use super::*;

    fn numbers(values: &[u32]) -> Vec<u8> {
        let mut bytes = Vec::new();
        Numbers::write(&mut bytes, values);
        bytes
    }

    #[test]
    fn numbers_have_the_smallest_width() {
        for (largest, width) in [(0, 1), (0xff, 1), (0x100, 2), (0x1_0000, 3), (u32::MAX, 4)] {
            let values = [largest, 0, largest / 2, 1];
            let bytes = numbers(&values);
            assert_eq!(bytes.len(), 5 + 4 * width, "{largest:#x}");
            let mut input = bytes.as_slice();
            let read = Numbers::read(&mut input).unwrap();
            assert!(input.is_empty());
            assert_eq!(
                (0..5).map_while(|i| read.get(i)).collect::<Vec<_>>(),
                values
            );
        }
    }

    #[test]
    fn a_table_gives_each_entry() {
        let entries = ["core", "", "vec", "a longer entry"];
        let mut bytes = Vec::new();
        Table::write(&mut bytes, &entries);
        Table::write::<&str>(&mut bytes, &[]);
        let mut input = bytes.as_slice();
        let table = Table::read(&mut input).unwrap();
        let read: Result<Vec<_>, _> = table.iter().collect();
        assert_eq!(read.unwrap(), entries.map(str::as_bytes));
        assert!(table.get(entries.len()).is_err());
        assert_eq!(Table::read(&mut input).unwrap().iter().count(), 0);
        assert!(input.is_empty());
    }

    #[test]
    fn wrong_widths_and_ends_are_errors() {
        let is_error = |bytes: &[u8]| Table::read(&mut &*bytes).is_err();
        let mut bytes = numbers(&[1, 2]);
        bytes.extend(b"ab");
        assert!(!is_error(&bytes));
        for width in [0, 2, 5, 255] {
            bytes[0] = width;
            assert!(is_error(&bytes), "width {width}");
        }
        // The last end is after the end of the input.
        assert!(is_error(&numbers(&[1, 2])));
        // The first entry ends after the second one.
        let mut bytes = numbers(&[2, 1]);
        bytes.extend(b"ab");
        let table = Table::read(&mut bytes.as_slice()).unwrap();
        assert!(table.get(0).is_err() && table.get(1).is_err());
    }

    /// Hashes that are not uniform make the start of the search wrong.
    #[test]
    fn the_search_finds_the_first_entry_for_all_distributions() {
        let equal = vec![7; 40];
        let low: Vec<u32> = (0..300).collect();
        let high: Vec<u32> = (0..300).map(|i| u32::MAX - 299 + i).collect();
        let uniform: Vec<u32> = (0..1000).map(|i| i * 4_294_967 + i % 7).collect();
        for hashes in [vec![], vec![u32::MAX], equal, low, high, uniform] {
            let bytes = numbers(&hashes);
            let hashes_read = Numbers::read(&mut bytes.as_slice()).unwrap();
            let index = HashIndex {
                hashes: hashes_read,
                rows: hashes_read,
            };
            let near = hashes
                .iter()
                .flat_map(|&h| [h.saturating_sub(1), h, h.saturating_add(1)]);
            for hash in near.chain([0, 1 << 31, u32::MAX]) {
                let expected = hashes.partition_point(|&h| h < hash);
                assert_eq!(
                    index.first(hash),
                    expected,
                    "{hash} in {} hashes",
                    hashes.len()
                );
            }
        }
    }

    #[test]
    fn the_index_finds_each_key_and_no_other() {
        let keys: Vec<String> = (0..5000)
            .map(|i| format!("package::module{i}::item"))
            .collect();
        let mut bytes = Vec::new();
        HashIndex::write(&mut bytes, keys.iter().cloned());
        let index = HashIndex::read(&mut bytes.as_slice()).unwrap();
        for (row, key) in keys.iter().enumerate() {
            assert!(index.find(key).any(|found| found == row), "{key}");
            let absent = format!("{key}s");
            assert!(index.find(&absent).all(|found| keys[found] != absent));
        }
    }
}
