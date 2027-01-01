//! Logos lexer for the textual IR, shared by both grammars (`full/mir/grammar`
//! and `semi/hir/grammar`) via their `extern` token declarations.
//!
//! The IR is machine-emitted, so the lexer is deliberately small and the error
//! path is coarse (a lex failure means a printer bug or corrupt input, not user
//! source). Identifiers borrow the input; integer literals are parsed eagerly.
//! A variable (`v1`) and a scalar type (`i64`) are also legal source names, so
//! their tokens keep the text, and [`number`] reads the number.

use std::borrow::Cow;
use std::str::FromStr;

use logos::Logos;
use reussir_syntax::lexer::is_identifier;

use crate::literal::Integer;

/// A lexed token. `'a` is the input lifetime ([`Token::Ident`] borrows it).
#[derive(Logos, Clone, Debug, PartialEq)]
#[logos(skip r"[ \t\r\n]+")]
pub enum Token<'a> {
    // ----- keywords -----
    #[token("bindings")]
    Bindings,
    #[token("drop_order")]
    DropOrder,
    #[token("pub")]
    Pub,
    #[token("regional")]
    Regional,
    #[token("fn")]
    Fn,
    #[token("record")]
    Record,
    #[token("struct")]
    Struct,
    #[token("enum")]
    Enum,
    #[token("value")]
    Value,
    #[token("shared")]
    Shared,
    #[token("field")]
    Field,
    #[token("fixed")]
    Fixed,
    #[token("extern")]
    Extern,
    #[token("trampoline")]
    Trampoline,
    #[token("import")]
    Import,
    #[token("ffi")]
    Ffi,
    #[token("texture")]
    Texture,
    #[token("glue")]
    Glue,
    #[token("transform")]
    Transform,
    #[token("trait")]
    Trait,
    #[token("lang")]
    Lang,
    #[token("sealed")]
    Sealed,
    #[token("impl")]
    Impl,
    #[token("const")]
    Const,
    #[token("type")]
    Type,
    #[token("transform_anchor")]
    TransformAnchor,
    #[token("inline")]
    Inline,
    #[token("cold")]
    Cold,
    #[token("mono_exported")]
    MonoExported,
    #[token("interface")]
    Interface,
    #[token("package")]
    Package,
    #[token("producer")]
    Producer,
    #[token("let")]
    Let,
    #[token("in")]
    In,
    #[token("while")]
    While,
    #[token("if")]
    If,
    #[token("then")]
    Then,
    #[token("else")]
    Else,
    #[token("match")]
    Match,
    #[token("switch")]
    Switch,
    #[token("region")]
    Region,
    #[token("async")]
    Async,
    #[token("launch")]
    Launch,
    #[token("as")]
    As,
    #[token("closure")]
    Closure,
    #[token("apply")]
    Apply,
    #[token("flex")]
    Flex,
    #[token("rigid")]
    Rigid,
    #[token("proj")]
    Proj,
    #[token("intrinsic")]
    Intrinsic,
    #[token("array")]
    Array,
    #[token("tensor")]
    TensorKw,
    #[token("assign")]
    Assign,
    #[token("scrut")]
    Scrut,
    #[token("uncovered")]
    Uncovered,
    #[token("unreachable")]
    Unreachable,
    #[token("Nullable")]
    Nullable,
    #[token("Cell")]
    Cell,
    #[token("RefCell")]
    RefCell,
    #[token("Atomic")]
    AtomicCell,
    #[token("Mutex")]
    MutexCell,
    #[token("FlatLock")]
    FlatLockCell,
    #[token("RwLock")]
    RwLockCell,
    #[token("Arc")]
    Arc,
    #[token("ConstSeq")]
    ConstSeq,
    #[token("Nat")]
    NatTy,
    #[token("Int")]
    IntTy,
    #[token("placement")]
    Placement,
    #[token("DefaultPlacement")]
    DefaultPlacement,
    #[token("Ptr")]
    Ptr,
    #[token("ConstPtr")]
    ConstPtr,
    #[token("GenericAddrSpace")]
    GenericAddrSpace,
    #[token("Simd")]
    Simd,
    #[token("type_offset")]
    TypeOffset,
    #[token("DevArray")]
    DevArray,
    #[token("Token")]
    StablehloToken,
    #[token("Future")]
    Future,
    #[token("Tensor")]
    Tensor,
    #[token("NonNull")]
    NonNull,
    #[token("Null")]
    Null,
    #[token("poison")]
    Poison,
    #[token("true")]
    True,
    #[token("false")]
    False,

    // ----- type keywords -----
    #[token("bool")]
    Bool,
    #[token("str")]
    Str,
    #[token("char")]
    Char,
    #[token("bf16")]
    BF16,
    /// `i<width>` — a signed integer type.
    #[regex(r"i[0-9]+", |l| l.slice(), priority = 3)]
    IntS(&'a str),
    /// `u<width>` — an unsigned integer type.
    #[regex(r"u[0-9]+", |l| l.slice(), priority = 3)]
    IntU(&'a str),
    /// `f<width>` — an IEEE float type (16/32/64).
    #[regex(r"f(16|32|64)", |l| l.slice(), priority = 3)]
    Fp(&'a str),

    // ----- punctuation -----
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
    Lt,
    #[token(">")]
    Gt,
    #[token(":")]
    Colon,
    #[token("::")]
    ColonColon,
    #[token(";")]
    Semi,
    #[token(",")]
    Comma,
    #[token(".")]
    Dot,
    /// The span-range separator (`@start..end`). Longest-match beats `Dot`,
    /// and the float regex requires a digit after its dot, so `12..34` lexes
    /// `Int(12) DotDot Int(34)`.
    #[token("..")]
    DotDot,
    #[token("=")]
    Eq,
    #[token("->")]
    Arrow,
    #[token("=>")]
    FatArrow,
    #[token("@")]
    At,
    #[token("#")]
    Hash,
    #[token("_", priority = 3)]
    Underscore,
    #[token("?")]
    Question,

    // ----- operators -----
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
    #[token("&&")]
    AndAnd,
    #[token("||")]
    OrOr,
    #[token("<=")]
    Le,
    #[token(">=")]
    Ge,
    #[token("==")]
    EqEq,
    #[token("!=")]
    Ne,
    #[token("!")]
    Bang,
    #[token("&")]
    Amp,
    #[token("|")]
    Pipe,
    #[token("^")]
    Caret,

    // ----- literals & identifiers -----
    /// `v<id>` — a local variable.
    #[regex(r"v[0-9]+", |l| l.slice(), priority = 3)]
    Var(&'a str),
    /// `$<id>` — a generic parameter (HIR only).
    #[regex(r"\$[0-9]+", |l| l.slice()[1..].parse().ok())]
    Generic(u32),
    /// `?<id>` — an unsolved inference hole (HIR only).
    #[regex(r"\?[0-9]+", |l| l.slice()[1..].parse().ok())]
    Hole(u32),
    /// An integer literal, arbitrary precision (constants print at full
    /// width). A leading `-` is part of the token when directly adjacent —
    /// negative constants exist in MIR via literal-negation folding, and the
    /// printer always spaces binary operators (`a - 1`), so adjacency is
    /// unambiguous in machine-emitted text.
    #[regex(r"-?[0-9]+", |l| l.slice().parse().ok())]
    Int(Integer),
    /// A floating-point literal, kept as its raw text: the grammar parses it
    /// into an exact [`crate::literal::FloatLit`] where a float value is
    /// expected, and *splits* it where it is really two adjacent scrutinee
    /// path indices (`scrut.0.1` lexes `0.1` as one float-shaped token).
    #[regex(r"-?[0-9]+\.[0-9]+([eE][+-]?[0-9]+)?", |l| l.slice())]
    #[regex(r"-?[0-9]+[eE][+-]?[0-9]+", |l| l.slice())]
    Float(&'a str),
    /// A bare identifier (symbol bodies after `@`, source names, paths). Matches
    /// Unicode XID like the surface lexer, so source identifiers round-trip.
    #[regex(r"[A-Za-z_[^\x00-\x7F]][0-9A-Za-z_[^\x00-\x7F]]*", ident)]
    Ident(&'a str),
    /// The text of a double-quoted string, without its escapes.
    #[regex(r#""([^"\\]|\\.)*""#, |l| quoted_body(l.slice()))]
    Quoted(Cow<'a, str>),
}

fn ident<'a>(lex: &mut logos::Lexer<'a, Token<'a>>) -> Option<&'a str> {
    let text = lex.slice();
    is_identifier(text).then_some(text)
}

fn quoted_body(raw: &str) -> Cow<'_, str> {
    let body = raw
        .strip_prefix('"')
        .and_then(|s| s.strip_suffix('"'))
        .unwrap_or(raw);
    unescape_debug_str(body)
}

fn unescape_debug_str(body: &str) -> Cow<'_, str> {
    if !body.contains('\\') {
        return Cow::Borrowed(body);
    }

    let mut out = String::with_capacity(body.len());
    let mut chars = body.chars().peekable();

    while let Some(c) = chars.next() {
        if c != '\\' {
            out.push(c);
            continue;
        }

        let Some(escaped) = chars.next() else {
            out.push('\\');
            break;
        };

        match escaped {
            '0' => out.push('\0'),
            'n' => out.push('\n'),
            'r' => out.push('\r'),
            't' => out.push('\t'),
            '\\' => out.push('\\'),
            '"' => out.push('"'),
            'u' if chars.peek() == Some(&'{') => {
                chars.next();
                let mut digits = String::new();
                let mut closed = false;

                for h in chars.by_ref() {
                    if h == '}' {
                        closed = true;
                        break;
                    }
                    digits.push(h);
                }

                if closed
                    && let Ok(code) = u32::from_str_radix(&digits, 16)
                    && let Some(ch) = char::from_u32(code)
                {
                    out.push(ch);
                    continue;
                }

                out.push_str("\\u{");
                out.push_str(&digits);
                if closed {
                    out.push('}');
                }
            }
            other => {
                out.push('\\');
                out.push(other);
            }
        }
    }

    Cow::Owned(out)
}

/// A lexing failure: the byte span that did not match any token.
#[derive(Clone, Debug, PartialEq, Eq, Default)]
pub struct LexError {
    pub span: std::ops::Range<usize>,
}

/// Lex `input` into the `(start, token, end)` triples lalrpop consumes.
pub fn lex(input: &str) -> impl Iterator<Item = Result<(usize, Token<'_>, usize), LexError>> {
    Token::lexer(input).spanned().map(|(tok, span)| match tok {
        Ok(t) => Ok((span.start, t, span.end)),
        Err(()) => Err(LexError { span }),
    })
}

/// The number after the first letter of a token such as `v12` or `i64`.
/// `start` is the position of the token.
pub(crate) fn number<T: FromStr>(start: usize, text: &str) -> Result<T, LexError> {
    text[1..].parse().map_err(|_| LexError {
        span: start..start + text.len(),
    })
}

/// A user debug name in an identifier position (parameter and let names,
/// variant names), as the IR printers spell it: bare when this lexer reads
/// it back as exactly one plain identifier, quoted otherwise — a name that
/// collides with an IR keyword (a parameter named `value`, a variant named
/// `Null`) or is not identifier-shaped. The grammars' `DebugName` accepts
/// both spellings, so names round-trip whatever they are.
pub(crate) fn spell_name(name: &str) -> Cow<'_, str> {
    let mut lexer = <Token as logos::Logos>::lexer(name);
    let bare =
        matches!(lexer.next(), Some(Ok(Token::Ident(s))) if s == name) && lexer.next().is_none();
    if bare {
        Cow::Borrowed(name)
    } else {
        Cow::Owned(format!("{name:?}"))
    }
}
