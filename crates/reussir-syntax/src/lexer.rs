//! Tokenizer for the Reussir surface language, built on [`logos`].
//!
//! Lexical conventions:
//!
//! * identifiers follow Unicode XID rules (`XID_Start` then `XID_Continue*`,
//!   or `_` then `XID_Continue+`),
//! * `//` line comments and (non-nesting) `/* ... */` block comments,
//! * integers are digit runs — decimal, or `0x`/`0o`/`0b` radix literals —
//!   with `_` separators (`1_000`, `0xFF_FF`); floats are decimal digit runs
//!   with a fraction and/or exponent (`1.5`, `1e3`, `2.5e-7`, `1_0.5`); an
//!   identifier character cannot follow a number (`1u64`, `1as`),
//! * strings are double-quoted and characters are single-quoted, following
//!   Rust's escape grammar (`\n`, `\xNN`, `\u{...}`, ...); the lexer scans
//!   the token extent and both validation (here) and decoding (in the AST
//!   emitter) go through [`crate::literal`],
//! * a foreign block starts with `[{` and ends with `}]`; the text between them
//!   is opaque, except that `[{[{` and `}]}]` stand for `[{` and `}]`.
//!
//! Keyword policy: only the words that introduce syntactic forms become
//! keyword tokens. Contextual words (`trampoline`, capability names like
//! `shared`/`flex`, primitive type names like `i32`/`bool`) are lexed as
//! identifiers and matched by text in the parser, so they stay usable as
//! ordinary names.

use logos::Logos;
use std::ops::Range;
use unicode_ident::{is_xid_continue, is_xid_start};

use crate::kind::SyntaxKind;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct LexError {
    pub span: (u32, u32),
    pub message: &'static str,
}

/// Classified lexical error. Literal and comment callbacks report the precise
/// failure; input that matches no token pattern falls out of logos as the
/// `Unrecognized` default and is refined by shape in [`tokenize`].
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum LexErrorKind {
    #[default]
    Unrecognized,
    UnterminatedString,
    InvalidString,
    UnterminatedChar,
    InvalidChar,
    InvalidNumber,
    UnterminatedBlockComment,
    UnterminatedForeignBlock,
    /// A `[{` in a foreign block without an escape, at this offset in the token.
    UnescapedForeignBlockStart(usize),
}

#[derive(Logos, Debug, Clone, Copy, PartialEq, Eq)]
// Clippy reads the shared callback of the number patterns as a repeated attribute.
#[allow(clippy::duplicated_attributes)]
#[logos(error = LexErrorKind)]
pub enum RawToken {
    #[regex(r"[ \t\r\n\u{0B}\u{0C}]+")]
    Whitespace,
    #[regex(r"//[^\n]*")]
    LineComment,
    #[token("/*", lex_block_comment)]
    BlockComment,

    #[regex(r"[A-Za-z_]|[^\x00-\x7F]", lex_ident)]
    Ident(IdentClass),

    // Decimal, hex, octal, and binary integers, with `_` digit separators
    // (which cannot lead: a radix run needs at least one real digit). A
    // digit-less prefix like `0x`/`0x_` is a lex error — logos does not
    // backtrack to the shorter `0` match — reported as "invalid numeric
    // literal" (see `tokenize`'s error classification).
    #[regex(r"[0-9][0-9_]*", end_number)]
    #[regex(r"0[xX]_*[0-9a-fA-F][0-9a-fA-F_]*", end_number)]
    #[regex(r"0[oO]_*[0-7][0-7_]*", end_number)]
    #[regex(r"0[bB]_*[01][01_]*", end_number)]
    Int,
    // A float needs a fractional part, an exponent, or both; a bare digit
    // run is an integer. Fraction and exponent digits also take `_`
    // separators (never leading).
    #[regex(r"[0-9][0-9_]*\.[0-9][0-9_]*([eE][+-]?[0-9][0-9_]*)?", end_number)]
    #[regex(r"[0-9][0-9_]*[eE][+-]?[0-9][0-9_]*", end_number)]
    Float,

    #[token("\"", lex_string)]
    String,
    #[token("'", lex_char)]
    Char,
    #[token("[{", lex_foreign_block)]
    RawMlirLiteral,

    #[token("::")]
    PathSep,
    #[token("->")]
    Arrow,
    #[token("=>")]
    FatArrow,
    #[token(":=")]
    ColonEq,
    #[token("==")]
    EqEq,
    #[token("!=")]
    BangEq,
    #[token("<=")]
    LtEq,
    #[token(">=")]
    GtEq,
    #[token("&&")]
    AmpAmp,
    #[token("||")]
    PipePipe,
    #[token("..")]
    DotDot,
    #[token("(")]
    LParen,
    #[token(")")]
    RParen,
    #[token("{")]
    LBrace,
    #[token("}")]
    RBrace,
    #[token("[")]
    LBracket,
    #[token("]")]
    RBracket,
    #[token("<")]
    LAngle,
    #[token(">")]
    RAngle,
    #[token(":")]
    Colon,
    #[token(";")]
    Semicolon,
    #[token(",")]
    Comma,
    #[token(".")]
    Dot,
    #[token("=")]
    Eq,
    #[token("+")]
    Plus,
    #[token("-")]
    Minus,
    #[token("*")]
    Star,
    #[token("/")]
    Slash,
    #[token("%")]
    Percent,
    #[token("!")]
    Bang,
    #[token("|")]
    Pipe,
    #[token("&")]
    Amp,
    #[token("^")]
    Caret,
    #[token("#")]
    Pound,
    #[token("?")]
    Question,
}

/// Pre-classified identifier-or-keyword. Hard keywords get their own class;
/// everything else (including contextual keywords) stays `Plain`. The text `_`
/// alone is not an identifier, but punctuation.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum IdentClass {
    Plain,
    Underscore,
    Fn,
    Struct,
    Enum,
    Pub,
    Mod,
    Let,
    If,
    While,
    Else,
    Match,
    Regional,
    Async,
    Extern,
    As,
    True,
    False,
    Import,
}

/// Whether `text` has the characters of an identifier. This includes `_`.
pub fn is_identifier(text: &str) -> bool {
    text.starts_with(|c| c == '_' || is_xid_start(c)) && text.chars().skip(1).all(is_xid_continue)
}

/// Whether `text` is a name that only the compiler can use: `__[A-Z].*`.
fn is_reserved(text: &str) -> bool {
    matches!(text.as_bytes(), [b'_', b'_', b'A'..=b'Z', ..])
}

/// Extend the token over the `XID_Continue` characters after it, and return
/// whether there are any.
fn bump_xid_continue(lex: &mut logos::Lexer<RawToken>) -> bool {
    let rest = lex.remainder();
    let len = rest.find(|c| !is_xid_continue(c)).unwrap_or(rest.len());
    lex.bump(len);
    len != 0
}

/// Check the end of a numeric literal. An identifier character after it makes
/// the full word one invalid literal.
fn end_number(lex: &mut logos::Lexer<RawToken>) -> Result<(), LexErrorKind> {
    if bump_xid_continue(lex) {
        return Err(LexErrorKind::InvalidNumber);
    }
    Ok(())
}

/// Scan an identifier, a keyword, or `_` after the first character.
fn lex_ident(lex: &mut logos::Lexer<RawToken>) -> Result<IdentClass, LexErrorKind> {
    if !lex.slice().starts_with(|c| c == '_' || is_xid_start(c)) {
        return Err(LexErrorKind::Unrecognized);
    }
    bump_xid_continue(lex);
    Ok(classify_ident(lex.slice()))
}

fn classify_ident(text: &str) -> IdentClass {
    match text {
        "_" => IdentClass::Underscore,
        "fn" => IdentClass::Fn,
        "struct" => IdentClass::Struct,
        "enum" => IdentClass::Enum,
        "pub" => IdentClass::Pub,
        "mod" => IdentClass::Mod,
        "let" => IdentClass::Let,
        "if" => IdentClass::If,
        "while" => IdentClass::While,
        "else" => IdentClass::Else,
        "match" => IdentClass::Match,
        "regional" => IdentClass::Regional,
        "async" => IdentClass::Async,
        "extern" => IdentClass::Extern,
        "as" => IdentClass::As,
        "true" => IdentClass::True,
        "false" => IdentClass::False,
        "import" => IdentClass::Import,
        _ => IdentClass::Plain,
    }
}

/// Scan a (non-nesting) block comment after the opening `/*`.
fn lex_block_comment(lex: &mut logos::Lexer<RawToken>) -> Result<(), LexErrorKind> {
    let rest = lex.remainder();
    match rest.find("*/") {
        Some(idx) => {
            lex.bump(idx + 2);
            Ok(())
        }
        None => {
            lex.bump(rest.len());
            Err(LexErrorKind::UnterminatedBlockComment)
        }
    }
}

/// Scan a foreign block after the opening `[{`. The block ends at the first
/// `}]` that is not part of the escape `}]}]`, and a `[{` inside the block must
/// be part of the escape `[{[{`. Braces, comments and literals of the foreign
/// language have no effect.
///
/// After an error the scan continues to the end of the block, so that the text
/// of the block does not cause more errors.
fn lex_foreign_block(lex: &mut logos::Lexer<RawToken>) -> Result<(), LexErrorKind> {
    let bytes = lex.remainder().as_bytes();
    let mut unescaped_start = None;
    let mut escape_end = 0;
    for i in memchr::memchr2_iter(b'[', b'}', bytes) {
        let Some(pair @ (b"[{" | b"}]")) = bytes.get(i..i + 2) else {
            continue;
        };
        if i < escape_end {
            continue;
        }
        if bytes[i + 2..].starts_with(pair) {
            escape_end = i + 4;
        } else if pair == b"[{" {
            unescaped_start.get_or_insert(lex.slice().len() + i);
        } else {
            lex.bump(i + 2);
            return match unescaped_start {
                None => Ok(()),
                Some(at) => Err(LexErrorKind::UnescapedForeignBlockStart(at)),
            };
        }
    }
    lex.bump(bytes.len());
    Err(unescaped_start.map_or(
        LexErrorKind::UnterminatedForeignBlock,
        LexErrorKind::UnescapedForeignBlockStart,
    ))
}

/// Scan a string literal after the opening quote (it may span newlines) and
/// validate the whole token against Rust's string escape grammar.
fn lex_string(lex: &mut logos::Lexer<RawToken>) -> Result<(), LexErrorKind> {
    if !scan_quoted(lex, b'\"', false) {
        return Err(LexErrorKind::UnterminatedString);
    }
    match crate::literal::parse_string(lex.slice()) {
        Ok(_) => Ok(()),
        Err(_) => Err(LexErrorKind::InvalidString),
    }
}

/// Scan a character literal after the opening quote and validate the whole
/// token against Rust's char escape grammar (exactly one Unicode scalar
/// value). The scan stops at a newline so a stray `'` cannot swallow the
/// rest of the file.
fn lex_char(lex: &mut logos::Lexer<RawToken>) -> Result<(), LexErrorKind> {
    if !scan_quoted(lex, b'\'', true) {
        return Err(LexErrorKind::UnterminatedChar);
    }
    match crate::literal::parse_char(lex.slice()) {
        Ok(_) => Ok(()),
        Err(_) => Err(LexErrorKind::InvalidChar),
    }
}

/// Scan a quoted literal after its opening quote: a backslash escapes the
/// next character, and the literal ends at the first unescaped `quote`
/// (bumped into the token). Returns `false` when the literal is
/// unterminated — at end of input, or at the first newline when
/// `stop_at_newline` is set (the newline is left for the next token).
fn scan_quoted(lex: &mut logos::Lexer<RawToken>, quote: u8, stop_at_newline: bool) -> bool {
    let bytes = lex.remainder().as_bytes();
    let limit = if stop_at_newline {
        bytes
            .iter()
            .position(|&b| b == b'\n')
            .unwrap_or(bytes.len())
    } else {
        bytes.len()
    };
    let mut i = 0;
    while i < limit {
        match bytes[i] {
            b if b == quote => {
                lex.bump(i + 1);
                return true;
            }
            // Skipping the escaped byte is enough even for multi-byte
            // characters: UTF-8 continuation bytes never equal an ASCII
            // quote or backslash, so the scan resynchronizes by itself.
            b'\\' => i = (i + 2).min(limit),
            _ => i += 1,
        }
    }
    lex.bump(limit);
    false
}

impl RawToken {
    fn syntax_kind(self) -> SyntaxKind {
        match self {
            RawToken::Whitespace => SyntaxKind::Whitespace,
            RawToken::LineComment => SyntaxKind::LineComment,
            RawToken::BlockComment => SyntaxKind::BlockComment,
            RawToken::Ident(class) => match class {
                IdentClass::Plain => SyntaxKind::Ident,
                IdentClass::Underscore => SyntaxKind::Underscore,
                IdentClass::Fn => SyntaxKind::FnKw,
                IdentClass::Struct => SyntaxKind::StructKw,
                IdentClass::Enum => SyntaxKind::EnumKw,
                IdentClass::Pub => SyntaxKind::PubKw,
                IdentClass::Mod => SyntaxKind::ModKw,
                IdentClass::Let => SyntaxKind::LetKw,
                IdentClass::If => SyntaxKind::IfKw,
                IdentClass::While => SyntaxKind::WhileKw,
                IdentClass::Else => SyntaxKind::ElseKw,
                IdentClass::Match => SyntaxKind::MatchKw,
                IdentClass::Regional => SyntaxKind::RegionalKw,
                IdentClass::Async => SyntaxKind::AsyncKw,
                IdentClass::Extern => SyntaxKind::ExternKw,
                IdentClass::As => SyntaxKind::AsKw,
                IdentClass::True => SyntaxKind::TrueKw,
                IdentClass::False => SyntaxKind::FalseKw,
                IdentClass::Import => SyntaxKind::ImportKw,
            },
            RawToken::Int => SyntaxKind::IntLit,
            RawToken::Float => SyntaxKind::FloatLit,
            RawToken::String => SyntaxKind::StringLit,
            RawToken::Char => SyntaxKind::CharLit,
            RawToken::RawMlirLiteral => SyntaxKind::RawMlirLiteral,
            RawToken::PathSep => SyntaxKind::PathSep,
            RawToken::Arrow => SyntaxKind::Arrow,
            RawToken::FatArrow => SyntaxKind::FatArrow,
            RawToken::ColonEq => SyntaxKind::ColonEq,
            RawToken::EqEq => SyntaxKind::EqEq,
            RawToken::BangEq => SyntaxKind::BangEq,
            RawToken::LtEq => SyntaxKind::LtEq,
            RawToken::GtEq => SyntaxKind::GtEq,
            RawToken::AmpAmp => SyntaxKind::AmpAmp,
            RawToken::PipePipe => SyntaxKind::PipePipe,
            RawToken::DotDot => SyntaxKind::DotDot,
            RawToken::LParen => SyntaxKind::LParen,
            RawToken::RParen => SyntaxKind::RParen,
            RawToken::LBrace => SyntaxKind::LBrace,
            RawToken::RBrace => SyntaxKind::RBrace,
            RawToken::LBracket => SyntaxKind::LBracket,
            RawToken::RBracket => SyntaxKind::RBracket,
            RawToken::LAngle => SyntaxKind::LAngle,
            RawToken::RAngle => SyntaxKind::RAngle,
            RawToken::Colon => SyntaxKind::Colon,
            RawToken::Semicolon => SyntaxKind::Semicolon,
            RawToken::Comma => SyntaxKind::Comma,
            RawToken::Dot => SyntaxKind::Dot,
            RawToken::Eq => SyntaxKind::Eq,
            RawToken::Plus => SyntaxKind::Plus,
            RawToken::Minus => SyntaxKind::Minus,
            RawToken::Star => SyntaxKind::Star,
            RawToken::Slash => SyntaxKind::Slash,
            RawToken::Percent => SyntaxKind::Percent,
            RawToken::Bang => SyntaxKind::Bang,
            RawToken::Pipe => SyntaxKind::Pipe,
            RawToken::Amp => SyntaxKind::Amp,
            RawToken::Caret => SyntaxKind::Caret,
            RawToken::Pound => SyntaxKind::Pound,
            RawToken::Question => SyntaxKind::Question,
        }
    }
}

/// A lexed token: kind plus byte range into the source.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Token {
    pub kind: SyntaxKind,
    pub range: (u32, u32),
}

impl Token {
    pub fn text<'s>(&self, source: &'s str) -> &'s str {
        &source[self.range.0 as usize..self.range.1 as usize]
    }
}

/// Tokenize the whole source. Lexical errors (unterminated or invalid
/// literals, unterminated block comments, unrecognized characters) become
/// `ErrorToken`s so the syntax tree stays lossless, and are reported in the
/// error list.
pub fn tokenize(source: &str) -> (Vec<Token>, Vec<LexError>) {
    let mut tokens = Vec::new();
    let mut errors = Vec::new();
    let mut lexer = RawToken::lexer(source);
    while let Some(mut result) = lexer.next() {
        // A number that is not complete matches no pattern (`0x`, `1e`).
        if result == Err(LexErrorKind::Unrecognized)
            && lexer.slice().starts_with(|c: char| c.is_ascii_digit())
        {
            bump_xid_continue(&mut lexer);
            result = Err(LexErrorKind::InvalidNumber);
        }
        let Range { start, end } = lexer.span();
        let range = (start as u32, end as u32);
        match result {
            Ok(token) => {
                if is_reserved(lexer.slice()) {
                    errors.push(LexError {
                        span: range,
                        message: "names that start with `__` and an uppercase letter are reserved \
                                  for the compiler",
                    });
                }
                tokens.push(Token {
                    kind: token.syntax_kind(),
                    range,
                });
            }
            Err(kind) => {
                let mut span = range;
                let message = match kind {
                    LexErrorKind::UnterminatedString => "unterminated string literal",
                    LexErrorKind::InvalidString => "invalid string literal",
                    LexErrorKind::UnterminatedChar => "unterminated character literal",
                    LexErrorKind::InvalidChar => "invalid character literal",
                    LexErrorKind::InvalidNumber => "invalid numeric literal",
                    LexErrorKind::UnterminatedBlockComment => "unterminated block comment",
                    LexErrorKind::UnterminatedForeignBlock => "unterminated foreign block",
                    LexErrorKind::UnescapedForeignBlockStart(at) => {
                        let at = range.0 + at as u32;
                        span = (at, at + 2);
                        "`[{` in a foreign block must be written as `[{[{`"
                    }
                    LexErrorKind::Unrecognized => "unrecognized character",
                };
                errors.push(LexError { span, message });
                tokens.push(Token {
                    kind: SyntaxKind::ErrorToken,
                    range,
                });
            }
        }
    }
    (tokens, errors)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::kind::SyntaxKind as K;

    fn kinds(src: &str) -> Vec<SyntaxKind> {
        let (tokens, errors) = tokenize(src);
        assert!(errors.is_empty(), "unexpected lex errors: {errors:?}");
        tokens
            .iter()
            .map(|t| t.kind)
            .filter(|k| !k.is_trivia())
            .collect()
    }

    #[test]
    fn keywords_vs_identifiers() {
        assert_eq!(kinds("fn iffy"), vec![K::FnKw, K::Ident]);
        assert_eq!(kinds("if lettuce"), vec![K::IfKw, K::Ident]);
        // Contextual keywords stay identifiers.
        assert_eq!(kinds("shared trampoline i32 bool"), vec![K::Ident; 4]);
    }

    #[test]
    fn foreign_block_is_one_token() {
        for source in [
            "[{}]",
            // Only `[{` and `}]` are significant.
            "[{ if c == '{' { 1 } else { 0 } }]",
            r#"[{ "a string { /* " // a comment {
            }]"#,
            "[{ [[{[{ }}]}] }]",
            "[{[{[{}]}]}]",
        ] {
            assert_eq!(kinds(source), vec![K::RawMlirLiteral], "{source}");
        }
        assert_eq!(
            kinds("[{ a }] [{ b }]"),
            vec![K::RawMlirLiteral, K::RawMlirLiteral]
        );
    }

    #[test]
    fn malformed_foreign_block_is_reported() {
        for source in ["[{ a", "[{ a }", "[{ a }]}]"] {
            let (_, errors) = tokenize(source);
            assert_eq!(errors.len(), 1, "{source}");
            assert_eq!(errors[0].message, "unterminated foreign block", "{source}");
        }

        // The error is at the first `[{` without an escape, and the subsequent
        // tokens are not part of the block.
        let source = "[{ a [{ b [{ c }] fn";
        let (tokens, errors) = tokenize(source);
        assert_eq!(errors.len(), 1);
        assert_eq!(errors[0].span, (5, 7));
        assert!(errors[0].message.contains("`[{[{`"));
        assert_eq!(tokens.first().unwrap().text(source), "[{ a [{ b [{ c }]");
        assert_eq!(tokens.last().unwrap().kind, K::FnKw);
    }

    #[test]
    fn unicode_identifiers() {
        assert_eq!(kinds("变量 αβγ"), vec![K::Ident, K::Ident]);
        // `_` starts an identifier, but it is not an identifier alone.
        assert_eq!(kinds("_x __ _1 _é"), vec![K::Ident; 4]);
        assert_eq!(kinds("_ _"), vec![K::Underscore; 2]);
        // The compiler reserves `__[A-Z].*`.
        assert_eq!(kinds("__a __1 _Ab __éA"), vec![K::Ident; 4]);
        for src in ["__A", "__Ab"] {
            let (tokens, errors) = tokenize(src);
            assert_eq!(tokens[0].kind, K::Ident);
            assert!(errors[0].message.contains("reserved for the compiler"));
        }
        // A combining mark can continue an identifier, but not start it.
        assert_eq!(kinds("e\u{301}"), vec![K::Ident]);
        let (_, errors) = tokenize("\u{301}");
        assert_eq!(errors[0].message, "unrecognized character");
    }

    #[test]
    fn numbers() {
        assert_eq!(kinds("42"), vec![K::IntLit]);
        assert_eq!(kinds("1.5"), vec![K::FloatLit]);
        assert_eq!(kinds("1e3 2.5e-7"), vec![K::FloatLit, K::FloatLit]);
        // A dot after an integer is an access, not a float.
        assert_eq!(kinds("1.foo"), vec![K::IntLit, K::Dot, K::Ident]);
    }

    #[test]
    fn radix_literals_and_separators() {
        assert_eq!(kinds("0xFF 0o777 0b1010"), vec![K::IntLit; 3]);
        assert_eq!(kinds("0Xff_ff 0O7_7 0B1_0"), vec![K::IntLit; 3]);
        assert_eq!(kinds("1_000_000 1_"), vec![K::IntLit, K::IntLit]);
        assert_eq!(kinds("1_000.5 1_0e1_0"), vec![K::FloatLit, K::FloatLit]);
        // The full word is one invalid literal, if a radix prefix has no
        // digits, or if an identifier character follows the literal.
        for src in [
            "0x", "0x_", "0b2", "0b12", "0xfg", "1e", "1u64", "1as", "1.5f", "1e3_x", "1é",
        ] {
            let (tokens, errors) = tokenize(src);
            assert_eq!(errors.len(), 1, "`{src}`: {errors:?}");
            assert_eq!(errors[0].message, "invalid numeric literal", "`{src}`");
            assert_eq!(tokens.len(), 1, "`{src}`: {tokens:?}");
            assert_eq!(tokens[0].kind, K::ErrorToken, "`{src}`");
        }
        // `1._5` is not a float: a fraction cannot start with a separator.
        assert_eq!(kinds("1._5"), vec![K::IntLit, K::Dot, K::Ident]);
    }

    #[test]
    fn compound_punctuation() {
        assert_eq!(
            kinds("a->b := c"),
            vec![K::Ident, K::Arrow, K::Ident, K::ColonEq, K::Ident]
        );
        assert_eq!(kinds("a - b"), vec![K::Ident, K::Minus, K::Ident]);
        assert_eq!(kinds("std::io"), vec![K::Ident, K::PathSep, K::Ident]);
        assert_eq!(kinds(".."), vec![K::DotDot]);
    }

    #[test]
    fn strings_and_comments() {
        assert_eq!(kinds(r#""hello \"world\"""#), vec![K::StringLit]);
        assert_eq!(kinds(r"'x'"), vec![K::CharLit]);
        assert_eq!(kinds(r"'\n'"), vec![K::CharLit]);
        assert_eq!(kinds(r"'\x41'"), vec![K::CharLit]);
        assert_eq!(kinds(r"'\u{1F600}'"), vec![K::CharLit]);
        assert_eq!(kinds("a // comment\nb"), vec![K::Ident, K::Ident]);
        assert_eq!(kinds("a /* x ** y */ b"), vec![K::Ident, K::Ident]);
    }

    #[test]
    fn invalid_literals_are_rejected() {
        for (src, expected) in [
            // Escapes follow Rust's grammar; Haskell-isms are gone.
            (r"'\NUL'", "invalid character literal"),
            (r"''", "invalid character literal"),
            (r"'ab'", "invalid character literal"),
            (r#""bad \z escape""#, "invalid string literal"),
            // `\x` takes exactly two hex digits, capped at 0x7F.
            (r#""\xFF""#, "invalid string literal"),
        ] {
            let (tokens, errors) = tokenize(src);
            assert_eq!(errors.len(), 1, "`{src}`: {errors:?}");
            assert_eq!(errors[0].message, expected, "`{src}`");
            assert_eq!(tokens[0].kind, K::ErrorToken, "`{src}`");
        }
    }

    #[test]
    fn stray_quote_stops_at_newline() {
        // The scan for the closing `'` is bounded by the line end, so a
        // stray quote cannot pair with an apostrophe further down the file.
        let (tokens, errors) = tokenize("let x = 'a;\n// don't\nb");
        assert_eq!(errors.len(), 1, "{errors:?}");
        assert_eq!(errors[0].message, "unterminated character literal");
        let error = tokens.iter().find(|t| t.kind == K::ErrorToken).unwrap();
        assert_eq!(error.text("let x = 'a;\n// don't\nb"), "'a;");
        // The lines after the stray quote still lex normally.
        assert_eq!(tokens.last().unwrap().kind, K::Ident);
    }

    #[test]
    fn strings_may_span_newlines() {
        assert_eq!(kinds("\"one\ntwo\""), vec![K::StringLit]);
    }

    #[test]
    fn lex_errors_are_recovered() {
        let (tokens, errors) = tokenize("a \"unterminated");
        assert_eq!(errors.len(), 1);
        assert_eq!(errors[0].message, "unterminated string literal");
        assert_eq!(tokens.last().unwrap().kind, K::ErrorToken);
    }
}
