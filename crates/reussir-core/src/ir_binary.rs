//! The binary form of an IR file.
//!
//! | Bytes | Content |
//! |---|---|
//! | 0..8 | the magic number |
//! | 8..12 | [`BINARY_FORMAT`] |
//! | 12..16 | the length of the header |
//! | 16..24 | the length of the body |
//! | 24..56 | the BLAKE3 hash of all other bytes of the file |
//! | 56.. | the header, then the body |
//!
//! The numbers are little-endian. The header is a `postcard` value. The body of
//! HIR and of a package interface is in [`crate::semi::hir::interface`], and the
//! one of MIR in [`crate::full::mir::raw::Program::write`].

use std::cmp::Ordering;
use std::fmt;
use std::ops::Range;

use serde::de::DeserializeOwned;
use serde::{Deserialize, Serialize};

pub mod table;

/// The version of the layout and of the content of the body.
pub const BINARY_FORMAT: u32 = 1;

/// The start of the hash of the sources of this crate. A build with different
/// sources can give a different meaning to the same body.
pub const SOURCE_HASH: &str = env!("REUSSIR_CORE_SOURCE_HASH");

/// As in PNG, the first byte cannot start a UTF-8 text, and a conversion of
/// line endings damages the other bytes.
const MAGIC: [u8; 8] = *b"\x89RIR\r\n\x1a\n";

const CHECKSUM: Range<usize> = 24..24 + blake3::OUT_LEN;

/// The IR that a file contains.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub enum Form {
    Interface,
    Hir,
    Mir,
}

impl fmt::Display for Form {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(match self {
            Form::Interface => "a package interface",
            Form::Hir => "HIR",
            Form::Mir => "MIR",
        })
    }
}

/// The description of a file. All formats keep this type as it is, because the
/// error for a different format names the producer.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct Header {
    pub form: Form,
    pub package: Option<String>,
    /// The version string of the compiler that wrote the file.
    pub producer: String,
}

#[derive(Debug, thiserror::Error)]
pub enum Error {
    #[error("not a binary IR file")]
    NotBinary,
    #[error(
        "binary IR format {format} from `{producer}` is not supported (this compiler reads format {BINARY_FORMAT})"
    )]
    UnsupportedFormat { format: u32, producer: String },
    #[error("the binary IR file is cut short")]
    CutShort,
    #[error("the binary IR file has extra bytes")]
    ExtraBytes,
    #[error("the binary IR file is damaged: its checksum does not match")]
    Checksum,
    #[error("the binary IR file has invalid content: {0}")]
    Content(#[from] postcard::Error),
    #[error("the binary IR file has a table that is not valid")]
    Table,
}

/// Whether `bytes` start as a binary IR file.
pub fn is_binary(bytes: &[u8]) -> bool {
    bytes.starts_with(&MAGIC)
}

/// Read the header. `bytes` can end after the header, so this function does not
/// compare the checksum.
pub fn read_header(bytes: &[u8]) -> Result<Header, Error> {
    from_bytes(split(bytes)?.header)
}

/// Write a file.
pub fn encode(header: &Header, body: &[u8]) -> Vec<u8> {
    let header = to_bytes(header);
    let header_len = u32::try_from(header.len()).expect("the header is shorter than 4 GiB");

    let mut file = Vec::with_capacity(CHECKSUM.end + header.len() + body.len());
    file.extend(MAGIC);
    file.extend(BINARY_FORMAT.to_le_bytes());
    file.extend(header_len.to_le_bytes());
    file.extend((body.len() as u64).to_le_bytes());
    file.extend([0; CHECKSUM.end - CHECKSUM.start]);
    file.extend(header);
    file.extend(body);
    let checksum = checksum(&file);
    file[CHECKSUM].copy_from_slice(checksum.as_bytes());
    file
}

/// Read the header and the body of a complete file.
pub fn decode(bytes: &[u8]) -> Result<(Header, &[u8]), Error> {
    let parts = split(bytes)?;
    match (parts.body.len() as u64).cmp(&parts.body_len) {
        Ordering::Less => return Err(Error::CutShort),
        Ordering::Greater => return Err(Error::ExtraBytes),
        Ordering::Equal => {}
    }
    if parts.checksum != checksum(bytes) {
        return Err(Error::Checksum);
    }
    Ok((from_bytes(parts.header)?, parts.body))
}

/// The parts of a file, before the checks of the body length and the checksum.
struct Parts<'a> {
    body_len: u64,
    checksum: blake3::Hash,
    header: &'a [u8],
    body: &'a [u8],
}

fn split(bytes: &[u8]) -> Result<Parts<'_>, Error> {
    let mut rest = bytes.strip_prefix(&MAGIC).ok_or(Error::NotBinary)?;
    let format = u32::from_le_bytes(take(&mut rest)?);
    let header_len = u32::from_le_bytes(take(&mut rest)?);
    let body_len = u64::from_le_bytes(take(&mut rest)?);
    let checksum = blake3::Hash::from_bytes(take(&mut rest)?);
    let (header, body) = rest
        .split_at_checked(header_len as usize)
        .ok_or(Error::CutShort)?;
    if format != BINARY_FORMAT {
        let Header { producer, .. } = from_bytes(header)?;
        return Err(Error::UnsupportedFormat { format, producer });
    }
    Ok(Parts {
        body_len,
        checksum,
        header,
        body,
    })
}

fn take<const N: usize>(bytes: &mut &[u8]) -> Result<[u8; N], Error> {
    let (first, rest) = bytes.split_first_chunk().ok_or(Error::CutShort)?;
    *bytes = rest;
    Ok(*first)
}

/// Encode a value that [`from_bytes`] can decode alone.
///
/// # Panics
///
/// If the `Serialize` implementation of `T` gives an error. A derived one has
/// no errors.
pub fn to_bytes<T: Serialize>(value: &T) -> Vec<u8> {
    span::reset();
    postcard::to_stdvec(value).expect("a derived `Serialize` has no errors")
}

/// Decode a value that uses all of `bytes`.
pub fn from_bytes<T: DeserializeOwned>(bytes: &[u8]) -> Result<T, Error> {
    span::reset();
    match postcard::take_from_bytes(bytes)? {
        (value, []) => Ok(value),
        _ => Err(Error::ExtraBytes),
    }
}

fn checksum(file: &[u8]) -> blake3::Hash {
    let mut hasher = blake3::Hasher::new();
    hasher.update(&file[..CHECKSUM.start]);
    hasher.update(&file[CHECKSUM.end..]);
    hasher.finalize()
}

/// `#[serde(with)]` for a source span.
///
/// The form is the length plus one, then the difference between the start and
/// the start of the span before it in the same value. No span is a zero.
pub mod span {
    use std::cell::Cell;

    use serde::de::{Deserializer, Error, SeqAccess, Visitor};
    use serde::{Serialize, Serializer};

    type Span = Option<(u32, u32)>;

    thread_local! {
        static PREVIOUS_START: Cell<u32> = const { Cell::new(0) };
    }

    pub(super) fn reset() {
        PREVIOUS_START.set(0);
    }

    pub fn serialize<S: Serializer>(span: &Span, serializer: S) -> Result<S::Ok, S::Error> {
        let Some((start, end)) = *span else {
            return 0u64.serialize(serializer);
        };
        // An end before the start wraps, here and in the reader.
        let len = end.wrapping_sub(start);
        let distance = i64::from(start) - i64::from(PREVIOUS_START.replace(start));
        (u64::from(len) + 1, distance).serialize(serializer)
    }

    pub fn deserialize<'de, D: Deserializer<'de>>(deserializer: D) -> Result<Span, D::Error> {
        deserializer.deserialize_tuple(2, SpanVisitor)
    }

    struct SpanVisitor;

    impl<'de> Visitor<'de> for SpanVisitor {
        type Value = Span;

        fn expecting(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
            f.write_str("a source span")
        }

        fn visit_seq<A: SeqAccess<'de>>(self, mut seq: A) -> Result<Span, A::Error> {
            let len_plus_one: u64 = seq
                .next_element()?
                .ok_or_else(|| A::Error::invalid_length(0, &self))?;
            let Some(len) = len_plus_one.checked_sub(1) else {
                return Ok(None);
            };
            let distance: i64 = seq
                .next_element()?
                .ok_or_else(|| A::Error::invalid_length(1, &self))?;
            let start = u64::from(PREVIOUS_START.get())
                .checked_add_signed(distance)
                .ok_or_else(|| A::Error::custom("the start of a source span is out of range"))?;
            let start = u32::try_from(start).map_err(A::Error::custom)?;
            let len = u32::try_from(len).map_err(A::Error::custom)?;
            PREVIOUS_START.set(start);
            Ok(Some((start, start.wrapping_add(len))))
        }
    }
}

/// `#[serde(with)]` for an integer of any size.
///
/// The form is the one of an `i64` in `postcard`: the zigzag number in groups of
/// 7 bits, the lowest group first. Each group but the last has the bit 0x80.
pub mod integer {
    use malachite_base::num::arithmetic::traits::{Parity, UnsignedAbs};
    use malachite_base::num::basic::traits::One;
    use malachite_base::num::conversion::traits::PowerOf2Digits;
    use serde::Serializer;
    use serde::de::{Deserializer, Error, SeqAccess, Visitor};
    use serde::ser::SerializeTuple;

    use crate::literal::{Integer, Natural};

    const MORE: u8 = 0x80;

    pub fn serialize<S: Serializer>(number: &Integer, serializer: S) -> Result<S::Ok, S::Error> {
        let mut zigzag = number.unsigned_abs() << 1u32;
        if *number < 0 {
            zigzag -= Natural::ONE;
        }
        let mut groups: Vec<u8> = zigzag.to_power_of_2_digits_asc(7);
        let last = groups.pop().unwrap_or(0);
        let mut tuple = serializer.serialize_tuple(groups.len() + 1)?;
        for group in groups {
            tuple.serialize_element(&(group | MORE))?;
        }
        tuple.serialize_element(&last)?;
        tuple.end()
    }

    pub fn deserialize<'de, D: Deserializer<'de>>(deserializer: D) -> Result<Integer, D::Error> {
        // The last group shows the end.
        deserializer.deserialize_tuple(usize::MAX, GroupsVisitor)
    }

    struct GroupsVisitor;

    impl<'de> Visitor<'de> for GroupsVisitor {
        type Value = Integer;

        fn expecting(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
            f.write_str("an integer")
        }

        fn visit_seq<A: SeqAccess<'de>>(self, mut seq: A) -> Result<Integer, A::Error> {
            let mut groups = Vec::new();
            loop {
                let group: u8 = seq
                    .next_element()?
                    .ok_or_else(|| A::Error::invalid_length(groups.len(), &self))?;
                groups.push(group & !MORE);
                if group & MORE == 0 {
                    break;
                }
            }
            if matches!(groups[..], [_, .., 0]) {
                return Err(A::Error::custom("the last group of an integer is zero"));
            }
            let zigzag = Natural::from_power_of_2_digits_asc(7, groups.into_iter())
                .ok_or_else(|| A::Error::custom("a group of an integer is out of range"))?;
            let negative = zigzag.odd();
            let half = Integer::from(zigzag >> 1u32);
            Ok(if negative { !half } else { half })
        }
    }
}

/// `#[serde(with)]` for a field through which a type contains itself. The stack
/// grows as necessary, so the nesting has no limit.
pub mod nested {
    use serde::{Deserialize, Deserializer, Serialize, Serializer};

    const RED_ZONE: usize = 128 * 1024;
    const GROWTH: usize = 4 * 1024 * 1024;

    pub fn serialize<T: Serialize, S: Serializer>(
        value: &T,
        serializer: S,
    ) -> Result<S::Ok, S::Error> {
        stacker::maybe_grow(RED_ZONE, GROWTH, || value.serialize(serializer))
    }

    pub fn deserialize<'de, T: Deserialize<'de>, D: Deserializer<'de>>(
        deserializer: D,
    ) -> Result<T, D::Error> {
        stacker::maybe_grow(RED_ZONE, GROWTH, || T::deserialize(deserializer))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::drop_order::DropOrder;
    use crate::ir_table::StringLiteral;
    use crate::launch::LaunchConfig;
    use crate::literal::{FloatLit, parse_float, parse_int};
    use crate::semi::const_eval::ConstScalar;
    use crate::semi::hir::InlineMode;
    use crate::semi::ty::{BigIntTy, CellKind, PtrKind};
    use crate::surface::CtorForm;

    #[derive(Debug, PartialEq, Serialize, Deserialize)]
    struct Program {
        drop_order: DropOrder,
        launch: LaunchConfig,
        inline: Option<InlineMode>,
        tys: (BigIntTy, CellKind, PtrKind),
        forms: Vec<CtorForm<Vec<String>>>,
        strings: Vec<StringLiteral>,
        body: Expr,
    }

    #[derive(Debug, PartialEq, Serialize, Deserialize)]
    struct Expr {
        #[serde(with = "nested")]
        kind: Box<Kind>,
        #[serde(with = "span")]
        span: Option<(u32, u32)>,
    }

    #[derive(Debug, PartialEq, Serialize, Deserialize)]
    enum Kind {
        Const(ConstScalar),
        Not(Expr),
        Seq(Vec<Expr>),
    }

    fn expr(kind: Kind, span: Option<(u32, u32)>) -> Expr {
        Expr {
            kind: Box::new(kind),
            span,
        }
    }

    fn header() -> Header {
        Header {
            form: Form::Interface,
            package: Some("demo".to_owned()),
            producer: "rrc 0.1.0".to_owned(),
        }
    }

    fn program() -> Program {
        let int = |text: &str| ConstScalar::Int(parse_int(text));
        let negative = |text: &str| ConstScalar::Int(-parse_int(text));
        let scalars = [
            (int("0"), Some((40, 41))),
            (int("5"), Some((7, 8))),
            (negative("5"), None),
            (int("18446744073709551616"), Some((u32::MAX - 1, u32::MAX))),
            (negative("0x1_0000_0000_0000_0000_0000_0000"), Some((0, 0))),
            (ConstScalar::Float(parse_float("0.0")), Some((9, 3))),
            (ConstScalar::Float(parse_float("2.5e-7").neg()), None),
            (ConstScalar::Bool(true), Some((0, u32::MAX))),
            (ConstScalar::Char(0x1f600), Some((12, 15))),
        ];
        let items = scalars
            .into_iter()
            .map(|(scalar, span)| expr(Kind::Const(scalar), span))
            .collect();
        Program {
            drop_order: DropOrder::Forward,
            launch: LaunchConfig {
                backend_optimization_level: Some(2),
                disable_donation: true,
                constants: 1 << 63,
            },
            inline: Some(InlineMode::Substitution),
            tys: (BigIntTy::Int, CellKind::Rwlock, PtrKind::Const),
            forms: vec![
                CtorForm::Unit,
                CtorForm::Tuple,
                CtorForm::Named(vec!["left".to_owned(), "right".to_owned()]),
            ],
            strings: vec!["hello".to_owned().into()],
            body: expr(Kind::Not(expr(Kind::Seq(items), Some((3, 90)))), None),
        }
    }

    fn file() -> Vec<u8> {
        encode(&header(), &to_bytes(&program()))
    }

    fn read(file: &[u8]) -> Result<(Header, Program), Error> {
        let (header, body) = decode(file)?;
        Ok((header, from_bytes(body)?))
    }

    #[test]
    fn program_round_trips() {
        let file = file();
        assert!(is_binary(&file));
        assert_eq!(read(&file).unwrap(), (header(), program()));

        let body_len = to_bytes(&program()).len();
        let without_body = &file[..file.len() - body_len];
        assert_eq!(read_header(without_body).unwrap(), header());
    }

    #[test]
    fn damaged_files_are_errors() {
        let file = file();
        let is_error = |bytes: &[u8]| read(bytes).is_err();
        for len in 0..file.len() {
            assert!(is_error(&file[..len]), "cut to {len} bytes");
        }
        for at in 0..file.len() {
            let mut changed = file.clone();
            changed[at] ^= 1;
            assert!(is_error(&changed), "changed byte {at}");
        }
        let longer = [file.as_slice(), &[0]].concat();
        assert!(matches!(read(&longer), Err(Error::ExtraBytes)));
    }

    #[test]
    fn a_different_format_names_the_producer() {
        let mut file = file();
        file[8..12].copy_from_slice(&(BINARY_FORMAT + 1).to_le_bytes());
        let message = "binary IR format 2 from `rrc 0.1.0` is not supported \
                       (this compiler reads format 1)";
        assert_eq!(read_header(&file).unwrap_err().to_string(), message);
        let error = decode(&file).unwrap_err();
        assert_eq!(error.to_string(), message);
    }

    #[test]
    fn deep_nesting_does_not_overflow_the_stack() {
        const DEPTH: usize = 100_000;
        // The loop also frees the nodes one by one.
        fn depth(mut node: Expr) -> usize {
            let mut depth = 0;
            while let Kind::Not(inner) = *node.kind {
                node = inner;
                depth += 1;
            }
            depth
        }
        let leaf = expr(Kind::Seq(Vec::new()), None);
        let deep = (0..DEPTH).fold(leaf, |node, _| expr(Kind::Not(node), None));
        let bytes = to_bytes(&deep);
        assert_eq!(depth(deep), DEPTH);
        assert_eq!(depth(from_bytes(&bytes).unwrap()), DEPTH);
    }

    #[test]
    fn values_that_the_writer_does_not_make_are_errors() {
        let read_span = |len_plus_one: u64, distance: i64| {
            let bytes = to_bytes(&(len_plus_one, distance));
            span::reset();
            span::deserialize(&mut postcard::Deserializer::from_bytes(&bytes))
        };
        assert_eq!(read_span(3, 7), Ok(Some((7, 9))));
        assert!(read_span(3, -1).is_err());
        assert!(read_span(3, i64::MAX).is_err());
        assert!(read_span(u64::MAX, 7).is_err());

        // The form of an integer is the one of an `i64`.
        let read_float =
            |mantissa: i64, exp10: i64| from_bytes::<FloatLit>(&to_bytes(&(mantissa, exp10)));
        assert_eq!(read_float(25, -1).unwrap(), parse_float("2.5"));
        assert!(read_float(250, -2).is_err());
        assert!(read_float(0, 1).is_err());

        let read_integer =
            |bytes: &[u8]| integer::deserialize(&mut postcard::Deserializer::from_bytes(bytes));
        assert_eq!(read_integer(&[0x80, 1]).unwrap(), 64);
        assert!(read_integer(&[0x80, 0]).is_err());
        assert!(read_integer(&[0x80]).is_err());
    }
}
