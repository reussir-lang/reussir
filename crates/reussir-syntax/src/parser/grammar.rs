//! Statement, type, and pattern grammar.
//!
//! Grammar summary:
//!
//! ```text
//! source-file ::= stmt*
//! stmt        ::= attribute* 'pub'? (fn-stmt | struct-stmt | enum-stmt | trait-stmt)
//!               | 'pub'? mod-stmt
//!               | import-stmt | impl-stmt | extern-stmt | transform-stmt
//! attribute   ::= '#' '[' name ('(' attribute-arg,* ')')? ']'
//! attribute-arg ::= name ('=' STRING)? | STRING
//! generics    ::= '<' generic-param,* '>'
//! generic-param ::= name (':' trait-ref ('+' trait-ref)*)?
//! trait-ref   ::= path type-args?
//! type-args   ::= '<' type-arg (',' type-arg)* ','? '>'
//! type-arg    ::= type | '_'
//! transform-stmt ::= 'transform' RAW-MLIR-LITERAL ';'
//! import-stmt ::= 'import' import-tree ';'
//! import-tree ::= path ('as' name | '::' '{' import-tree,* '}')?
//! fn-stmt     ::= 'regional'? 'fn' name generics? '(' params ')' ('->' '[flex]'? type)?
//!                     (block | ';' | RAW-MLIR-LITERAL ';')
//! trait-stmt  ::= 'trait' name generics? (':' trait-ref ('+' trait-ref)*)? '{' (trait-method | trait-const)* '}'
//! trait-method ::= attribute* 'regional'? 'fn' name generics? '(' params ')' ('->' '[flex]'? type)? ';'
//! trait-const ::= 'const' name ':' type ('=' expr)? ';'
//! impl-stmt   ::= 'impl' generics? (type-atom 'for')? type-atom '{' (impl-method | impl-const)* '}'
//! impl-method ::= attribute* pub? regional? fn ...
//! impl-const  ::= pub? 'const' name ':' type '=' expr ';'
//! struct-stmt ::= 'struct' capability? name generics? (named-fields | unnamed-fields | ';')
//! enum-stmt   ::= 'enum' capability? name generics? '{' variant,* '}'
//! mod-stmt    ::= 'mod' name ';'
//! extern-stmt ::= 'extern' STRING ('trampoline' STRING '=' path type-args? ';'
//!                                   | RAW-MLIR-LITERAL ';')
//! type        ::= segment ('->' type)?          (right associative)
//! segment     ::= '(' type,* ')' | '[' type ';' extents ']' | prim | path type-args?
//! extents     ::= extent (',' extent)* ','? | '..'
//! extent      ::= expr | '[' expr ']' | '_' | '?'
//! pattern     ::= pattern-kind ('if' expr)?
//! ```
//!
//! Identifier positions accept keyword tokens as well (the language has no
//! reserved words; see [`SyntaxKind::is_ident_like`]), and contextual words
//! such as capability names and primitive type names are plain identifiers
//! matched by text.

use super::{CompletedMarker, Marker, Parser, STACK_GROW, STACK_RED_ZONE};
use crate::kind::SyntaxKind::{self, *};

/// The contextual primitive type names the parser recognizes. Re-exported at
/// the crate root: downstream consumers that match on primitive names (the
/// AST emitter here, `surface` lowering in `reussir-core`) must cover exactly
/// this set, and their tests iterate it so a new entry cannot silently miss
/// one of the mirrors.
pub const PRIM_TYPES: &[&str] = &[
    "i8", "i16", "i32", "i64", "i128", "u8", "u16", "u32", "u64", "u128", "f16", "f32", "f64",
    "bfloat16", "bool", "str", "char", "unit",
];

/// The contextual capability names, under the same contract as
/// [`PRIM_TYPES`].
pub const CAPABILITIES: &[&str] = &["shared", "value", "flex", "rigid", "field", "regional"];

impl Parser<'_> {
    pub(crate) fn source_file(&mut self) {
        let m = self.start();
        while !self.at_eof() {
            if self.current().starts_stmt()
                || self.at_transform_stmt()
                || self.at_impl_stmt()
                || self.at_trait_stmt()
            {
                self.stmt();
            } else {
                // Statement-level recovery: collect the unexpected tokens
                // into an error node until something can start a statement
                // again.
                let e = self.start();
                self.error(format!(
                    "expected a top-level item (fn, struct, enum, mod, extern, impl, trait, transform, or import), found {}",
                    self.current().describe()
                ));
                while !self.at_eof()
                    && !self.current().starts_stmt()
                    && !self.at_transform_stmt()
                    && !self.at_impl_stmt()
                    && !self.at_trait_stmt()
                {
                    self.bump();
                }
                e.complete(self, ErrorNode);
            }
        }
        m.complete(self, SourceFile);
    }

    /// Optional outer attributes, optional `pub`, then one of the item forms.
    fn stmt(&mut self) {
        let m = self.start();
        let attributes = self.at(Pound).then(|| self.current_span());
        self.attrs_opt();
        let visibility = self.at(PubKw).then(|| self.current_span());
        if visibility.is_some() {
            self.bump();
        }
        self.check_stmt_prefix(attributes, visibility);
        match self.current() {
            RegionalKw | FnKw => self.fn_stmt(m),
            StructKw => self.struct_stmt(m),
            EnumKw => self.enum_stmt(m),
            ModKw => self.mod_stmt(m),
            ExternKw => self.extern_trampoline_stmt(m),
            ImportKw => self.import_stmt(m),
            Ident if self.at_transform_stmt() => self.transform_stmt(m),
            Ident if self.at_impl_stmt() => self.impl_stmt(m),
            Ident if self.at_trait_stmt() => self.trait_stmt(m),
            _ => {
                self.error(format!(
                    "expected `fn`, `struct`, `enum`, `mod`, `extern`, `impl`, `trait`, `transform`, or `import` after visibility, found {}",
                    self.current().describe()
                ));
                // Consume nothing further; the outer loop recovers.
                m.complete(self, ErrorNode);
            }
        }
    }

    /// Only functions, records, and traits can have attributes. Only these
    /// items and `mod` declarations can have `pub`.
    fn check_stmt_prefix(
        &mut self,
        attributes: Option<(u32, u32)>,
        visibility: Option<(u32, u32)>,
    ) {
        let (form, pub_note) = match self.current() {
            ModKw => ("a `mod` declaration", ""),
            ImportKw => ("an `import` declaration", "; re-exporting is not supported"),
            ExternKw => ("an `extern` item", ""),
            Ident if self.at_transform_stmt() => ("a `transform` item", ""),
            Ident if self.at_impl_stmt() => {
                ("an `impl` block", "; mark individual members `pub` instead")
            }
            _ => return,
        };
        if let Some(span) = attributes {
            self.error_at(span, format!("attributes are not allowed on {form}"));
        }
        if let Some(span) = visibility
            && !self.at(ModKw)
        {
            self.error_at(span, format!("`pub` is not allowed on {form}{pub_note}"));
        }
    }

    fn at_transform_stmt(&self) -> bool {
        self.at_ctx_kw("transform") && self.nth(1) == RawMlirLiteral
    }

    /// `impl` is contextual (the language has no reserved words): it heads an
    /// impl block only when followed by a generic-parameter list or a type
    /// name.
    fn at_impl_stmt(&self) -> bool {
        self.at_ctx_kw("impl") && (self.nth(1) == LAngle || self.nth(1).is_ident_like())
    }

    /// `trait` is likewise contextual: it heads a declaration only when its
    /// name follows. No generic-list case: the trait's name precedes its
    /// generics (unlike `impl<T>`).
    fn at_trait_stmt(&self) -> bool {
        self.at_ctx_kw("trait") && self.nth(1).is_ident_like()
    }

    /// `trait Name generics? (':' path ('+' path)*)? '{' (trait-method | trait-const | trait-type)* '}'`.
    /// Supertraits are bare `+`-separated paths; methods are signatures only.
    fn trait_stmt(&mut self, m: Marker) {
        self.bump(); // the `trait` ident
        self.expect_type_name("a trait name");
        if self.at(LAngle) {
            self.generic_param_list();
        }
        if self.at(Colon) {
            self.bump();
            self.path_type();
            while self.at(Plus) {
                self.bump();
                self.path_type();
            }
        }
        self.expect(LBrace);
        while !self.at(RBrace) && !self.at_eof() {
            if self.at_member_start(false) {
                let member = self.start();
                let attributed = self.at(Pound);
                self.attrs_opt();
                if let Some(member) = self.assoc_member(member, attributed, false) {
                    self.trait_method(member);
                }
            } else {
                // Member-level recovery: `pub` is not a member starter —
                // trait members take the trait's visibility.
                let e = self.start();
                self.error(format!(
                    "expected `fn`, `regional fn`, `const`, or `type` in a `trait` body, found {}",
                    self.current().describe()
                ));
                self.skip_to_member_start(false);
                e.complete(self, ErrorNode);
            }
        }
        self.expect(RBrace);
        m.complete(self, TraitStmt);
    }

    /// A trait method signature — `fn_stmt`'s body-less twin, completing an
    /// ordinary `FnStmt` node so downstream views project members uniformly.
    fn trait_method(&mut self, m: Marker) {
        if self.at(RegionalKw) {
            self.bump();
        }
        self.expect(FnKw);
        self.expect_ident("a method name");
        if self.at(LAngle) {
            self.generic_param_list();
        }
        self.param_list();
        if self.at(Arrow) {
            let r = self.start();
            self.bump();
            self.flex_flag_opt();
            self.type_();
            r.complete(self, RetType);
        }
        if self.at(Semicolon) {
            self.bump();
        } else if self.at(LBrace) {
            self.error(
                "trait methods are signatures; end the signature with `;`                  (default method bodies are not supported)",
            );
            // Consume the body losslessly so recovery continues at the next
            // member instead of cascading.
            self.block_expr();
            if self.at(Semicolon) {
                self.bump();
            }
        } else if self.at(RawMlirLiteral) {
            self.error("trait methods cannot have a foreign body");
            self.bump();
            if self.at(Semicolon) {
                self.bump();
            }
        } else {
            self.error("expected `;` after a trait method signature");
        }
        m.complete(self, FnStmt);
    }

    /// `impl generics? (Trait<args> 'for')? Type<args>? { (pub? (regional? fn ... | const ...))* }`.
    fn impl_stmt(&mut self, m: Marker) {
        self.bump(); // the `impl` ident
        if self.at(LAngle) {
            self.generic_param_list();
        }
        if self.at_prim_type() {
            let e = self.start();
            if self.nth_text(1) == "for" {
                self.error("the trait of an `impl` must be a named trait");
            } else {
                self.error("the target of `impl` must be a named type");
            }
            self.bump();
            e.complete(self, ErrorNode);
        } else if self.type_atom().is_none() {
            self.error("expected a type name as the `impl` target");
        }
        // `impl Trait<args> for Type`: a contextual `for` after the first
        // head makes it the trait reference and the next atom the target.
        // Greedy, single-shot: `impl for { }` is an inherent impl of a type
        // named `for` (the first atom consumed it), `impl for for X { }` a
        // trait named `for` implemented for `X`.
        if self.at_ctx_kw("for") {
            self.bump();
            // A primitive name is a legal trait-impl target (`impl PartialEq
            // for i64`): `core` declares the builtin impls this way. It
            // parses as an ordinary named atom; the semantic layer resolves
            // it to the scalar type.
            if self.type_atom().is_none() {
                self.error("expected a type name as the `impl` target after `for`");
            }
        }
        self.expect(LBrace);
        while !self.at(RBrace) && !self.at_eof() {
            if self.at_member_start(true) {
                let member = self.start();
                let attributed = self.at(Pound);
                self.attrs_opt();
                if self.at(PubKw) {
                    self.bump();
                }
                let Some(member) = self.assoc_member(member, attributed, true) else {
                    continue;
                };
                if self.at(RegionalKw) || self.at(FnKw) {
                    self.fn_stmt(member);
                } else {
                    self.error(format!(
                        "expected `fn`, `regional fn`, `const`, or `type` after visibility, found {}",
                        self.current().describe()
                    ));
                    member.complete(self, ErrorNode);
                }
            } else {
                // Member-level recovery: skip to something that can start a
                // member (or the closing brace) under an error node.
                let e = self.start();
                self.error(format!(
                    "expected `pub`, `fn`, `regional fn`, `const`, or `type` in an `impl` block, found {}",
                    self.current().describe()
                ));
                self.skip_to_member_start(true);
                e.complete(self, ErrorNode);
            }
        }
        self.expect(RBrace);
        m.complete(self, ImplStmt);
    }

    /// Whether a member of a `trait` body, or of an `impl` block, can start
    /// here. Only an `impl` member starts with `pub`.
    fn at_member_start(&self, in_impl: bool) -> bool {
        self.at(Pound)
            || (in_impl && self.at(PubKw))
            || self.at(RegionalKw)
            || self.at(FnKw)
            || self.at_assoc_const()
            || self.at_assoc_type()
    }

    fn skip_to_member_start(&mut self, in_impl: bool) {
        while !self.at_eof() && !self.at(RBrace) && !self.at_member_start(in_impl) {
            self.bump();
        }
    }

    /// An associated const or type after the attributes a member may have,
    /// which neither takes. Hands `member` back if neither starts here.
    fn assoc_member(&mut self, member: Marker, attributed: bool, in_impl: bool) -> Option<Marker> {
        let (kind, is_const) = match (self.at_assoc_const(), self.at_assoc_type()) {
            (true, _) => ("const", true),
            (_, true) => ("type", false),
            _ => return Some(member),
        };
        if attributed {
            self.error(format!(
                "attributes are not allowed on an associated {kind}"
            ));
        }
        if is_const {
            self.assoc_const(member, in_impl);
        } else {
            self.assoc_type(member, in_impl);
        }
        None
    }

    /// `const` is contextual (the language has no reserved words): it heads
    /// an associated const member only when the const's name follows.
    fn at_assoc_const(&self) -> bool {
        self.at_ctx_kw("const") && self.nth(1).is_ident_like()
    }

    /// An associated const member, completing a `ConstStmt`: a trait
    /// declares `const NAME: Type;`, optionally with a default value
    /// (`= expr`), and an impl defines `const NAME: Type = expr;`. A missing
    /// impl initializer still parses losslessly so recovery continues at
    /// the next member.
    fn assoc_const(&mut self, m: Marker, in_impl: bool) {
        self.bump(); // the `const` ident
        self.expect_ident("an associated const name");
        self.expect(Colon);
        self.type_();
        if self.at(Eq) {
            self.bump();
            self.expr();
        } else if in_impl {
            self.error(
                "expected `=` and an initializer for an associated const in an `impl` block",
            );
        }
        self.expect(Semicolon);
        m.complete(self, ConstStmt);
    }

    /// `type` is contextual, as `const` is: it heads an associated type
    /// member only when the type's name follows.
    fn at_assoc_type(&self) -> bool {
        self.at_ctx_kw("type") && self.nth(1).is_ident_like()
    }

    /// An associated type member, completing an `AssocTypeStmt`: a trait
    /// declares `type Name;`, optionally with a default (`= Type`), and an
    /// impl binds `type Name = Type;`.
    fn assoc_type(&mut self, m: Marker, in_impl: bool) {
        self.bump(); // the `type` ident
        self.expect_ident("an associated type name");
        if self.at(Eq) {
            self.bump();
            self.type_();
        } else if in_impl {
            self.error("expected `=` and a type for an associated type in an `impl` block");
        }
        self.expect(Semicolon);
        m.complete(self, AssocTypeStmt);
    }

    /// `transform [{ opaque MLIR }];`.
    fn transform_stmt(&mut self, m: Marker) {
        self.bump();
        self.expect(RawMlirLiteral);
        self.expect(Semicolon);
        m.complete(self, TransformStmt);
    }

    fn fn_stmt(&mut self, m: Marker) {
        if self.at(RegionalKw) {
            self.bump();
        }
        self.expect(FnKw);
        self.expect_ident("a function name");
        if self.at(LAngle) {
            self.generic_param_list();
        }
        self.param_list();
        if self.at(Arrow) {
            let r = self.start();
            self.bump();
            self.flex_flag_opt();
            self.type_();
            r.complete(self, RetType);
        }
        if self.at(Semicolon) {
            self.bump();
        } else if self.at(LBrace) {
            self.block_expr();
        } else if self.at(RawMlirLiteral) {
            // An opaque foreign body (`[{ Rust code }]`) for FFI functions.
            self.bump();
            self.expect(Semicolon);
        } else {
            self.error("expected a function body (`{ ... }`, `[{ ... }];`) or `;`");
        }
        m.complete(self, FnStmt);
    }

    /// `( name : [flex]? type, ... )`.
    fn param_list(&mut self) {
        let m = self.start();
        if !self.expect(LParen) {
            m.complete(self, ParamList);
            return;
        }
        while !self.at(RParen) && !self.at_eof() {
            let param = self.start();
            self.expect_ident("a parameter name");
            self.expect(Colon);
            self.flex_flag_opt();
            self.type_();
            param.complete(self, Param);
            if self.at(Comma) {
                self.bump();
            } else {
                break;
            }
        }
        self.expect(RParen);
        m.complete(self, ParamList);
    }

    /// The name in the definition of a record, a trait, or a generic parameter,
    /// which cannot be the name of a primitive type or `fp8`.
    fn expect_type_name(&mut self, what: &str) {
        let name = self.current_text();
        if PRIM_TYPES.contains(&name) {
            self.error(format!(
                "`{name}` is the name of a primitive type and cannot be {what}"
            ));
        } else if name == "fp8" {
            self.error(format!(
                "`fp8` is reserved for 8-bit floating-point types and cannot be {what}"
            ));
        }
        self.expect_ident(what);
    }

    /// `<T, U: Bound + Other<T>>`.
    fn generic_param_list(&mut self) {
        let m = self.start();
        self.expect(LAngle);
        while !self.at(RAngle) && !self.at_eof() {
            let param = self.start();
            self.expect_type_name("a generic parameter name");
            if self.at(Colon) {
                self.bump();
                self.path_type();
                while self.at(Plus) {
                    self.bump();
                    self.path_type();
                }
            }
            param.complete(self, GenericParam);
            if self.at(Comma) {
                self.bump();
            } else {
                break;
            }
        }
        self.expect(RAngle);
        m.complete(self, GenericParamList);
    }

    fn struct_stmt(&mut self, m: Marker) {
        self.expect(StructKw);
        self.capability_opt();
        self.expect_type_name("a struct name");
        if self.at(LAngle) {
            self.generic_param_list();
        }
        if self.at(LBrace) {
            self.named_fields(false);
        } else if self.at(LParen) {
            self.unnamed_fields();
            if self.at(Semicolon) {
                self.bump();
            }
        } else if self.at(Semicolon) {
            // A unit struct, or an opaque record with `#[ffi(...)]`.
            self.bump();
        } else {
            self.error("expected `{` (named fields), `(` (unnamed fields), or `;`");
        }
        m.complete(self, StructStmt);
    }

    /// `{ pub? name: [field]? type, ... }`.
    fn named_fields(&mut self, variant: bool) {
        let m = self.start();
        self.expect(LBrace);
        while !self.at(RBrace) && !self.at_eof() {
            let f = self.start();
            // `pub` is also a legal field name (no reserved words); it is a
            // visibility marker only when not immediately followed by `:`.
            if !variant && self.at(PubKw) && self.nth(1) != Colon {
                let v = self.start();
                self.bump();
                v.complete(self, VisFlag);
            }
            self.expect_ident("a field name");
            self.expect(Colon);
            if !variant {
                self.field_flag_opt();
            }
            self.type_();
            f.complete(self, NamedField);
            if self.at(Comma) {
                self.bump();
            } else {
                break;
            }
        }
        self.expect(RBrace);
        m.complete(self, NamedFields);
    }

    /// `( pub? [field]? type, ... )`.
    fn unnamed_fields(&mut self) {
        let m = self.start();
        self.expect(LParen);
        while !self.at(RParen) && !self.at_eof() {
            let f = self.start();
            // `pub` is also a legal type name; it is a visibility marker only
            // when what follows cannot continue a type headed by `pub`.
            if self.at(PubKw) && !matches!(self.nth(1), Comma | RParen | PathSep | LAngle | Arrow) {
                let v = self.start();
                self.bump();
                v.complete(self, VisFlag);
            }
            self.field_flag_opt();
            self.type_();
            f.complete(self, UnnamedField);
            if self.at(Comma) {
                self.bump();
            } else {
                break;
            }
        }
        self.expect(RParen);
        m.complete(self, UnnamedFields);
    }

    fn enum_stmt(&mut self, m: Marker) {
        self.expect(EnumKw);
        self.capability_opt();
        self.expect_type_name("an enum name");
        if self.at(LAngle) {
            self.generic_param_list();
        }
        let vl = self.start();
        self.expect(LBrace);
        while !self.at(RBrace) && !self.at_eof() {
            let v = self.start();
            self.expect_ident("a variant name");
            if self.at(LBrace) {
                self.named_fields(true);
            } else if self.at(LParen) {
                self.bump();
                while !self.at(RParen) && !self.at_eof() {
                    self.type_();
                    if self.at(Comma) {
                        self.bump();
                    } else {
                        break;
                    }
                }
                self.expect(RParen);
            }
            v.complete(self, Variant);
            if self.at(Comma) {
                self.bump();
            } else {
                break;
            }
        }
        self.expect(RBrace);
        vl.complete(self, VariantList);
        m.complete(self, EnumStmt);
    }

    /// `mod name;`.
    fn mod_stmt(&mut self, m: Marker) {
        self.expect(ModKw);
        self.expect_ident("a module name");
        self.expect(Semicolon);
        m.complete(self, ModStmt);
    }

    /// `import import-tree;`.
    fn import_stmt(&mut self, m: Marker) {
        self.expect(ImportKw);
        self.import_tree();
        self.expect(Semicolon);
        m.complete(self, ImportStmt);
    }

    /// `path (as name)?`, or `path::{ import-tree, ... }` with a tolerated
    /// trailing comma. In a group, the path `self` names the path before the
    /// group.
    fn import_tree(&mut self) {
        stacker::maybe_grow(STACK_RED_ZONE, STACK_GROW, || {
            let m = self.start();
            self.path_impl(true);
            if self.at(AsKw) {
                self.bump();
                self.expect_ident("an import name");
            } else if self.at(PathSep) {
                self.bump();
                let group = self.start();
                self.expect(LBrace);
                while !self.at(RBrace) && !self.at_eof() {
                    self.import_tree();
                    if !self.at(RBrace) && !self.expect(Comma) {
                        break;
                    }
                }
                self.expect(RBrace);
                group.complete(self, ImportGroup);
            }
            m.complete(self, ImportTree);
        });
    }

    /// `extern "ABI" trampoline "sym" = path<T,...>;` or an opaque foreign
    /// source block `extern "rust" [{ ... }];`.
    fn extern_trampoline_stmt(&mut self, m: Marker) {
        self.expect(ExternKw);
        self.expect(StringLit);
        if self.at(RawMlirLiteral) {
            self.bump();
            self.expect(Semicolon);
            m.complete(self, ExternSourceStmt);
            return;
        }
        if self.at_ctx_kw("trampoline") {
            self.bump();
        } else {
            self.error(format!(
                "expected `trampoline` or `[{{ ... }}]`, found {}",
                self.current().describe()
            ));
        }
        self.expect(StringLit);
        self.expect(Eq);
        self.path();
        if self.at(LAngle) {
            self.type_arg_list();
        }
        self.expect(Semicolon);
        m.complete(self, ExternTrampolineStmt);
    }

    /// Zero or more outer attributes `#[ ... ]` preceding an item. Each is
    /// parsed as an `AttrList` node holding the bracketed contents verbatim
    /// (an identifier, optionally with a parenthesized argument list) so the
    /// surface layer can interpret e.g. `#[repr(fixed)]`. Unknown attributes
    /// parse fine here; the surface/HIR layers decide what they mean.
    fn attrs_opt(&mut self) {
        while self.at(Pound) {
            let m = self.start();
            self.bump();
            self.expect(LBracket);
            self.expect_ident("an attribute name");
            if self.at(LParen) {
                self.bump();
                while !self.at(RParen) && !self.at_eof() {
                    if self.at_ident_like() {
                        // A bare argument, or a `key = "value"` pair.
                        self.bump();
                        if self.at(Eq) {
                            self.bump();
                            self.expect(StringLit);
                        }
                    } else if self.at(StringLit) {
                        // A bare string argument (`#[lang("partial_eq")]`).
                        self.bump();
                    } else {
                        self.error("expected an attribute argument");
                        break;
                    }
                    if !self.at(Comma) {
                        break;
                    }
                    self.bump();
                }
                self.expect(RParen);
            }
            self.expect(RBracket);
            m.complete(self, AttrList);
        }
    }

    /// Optional `[shared]`, `[regional]`, ... on records.
    fn capability_opt(&mut self) {
        if !self.at(LBracket) {
            return;
        }
        let m = self.start();
        self.bump();
        if self.at(RegionalKw) || CAPABILITIES.iter().any(|c| self.at_ctx_kw(c)) {
            self.bump();
        } else {
            self.error(
                "expected a capability (`shared`, `value`, `flex`, `rigid`, `field`, or `regional`)",
            );
        }
        self.expect(RBracket);
        m.complete(self, Capability);
    }

    /// Optional `[field]` on record fields.
    fn field_flag_opt(&mut self) {
        self.flag_opt("field", FieldFlag);
    }

    /// Optional `[flex]` on parameters, return types, and let bindings.
    pub(crate) fn flex_flag_opt(&mut self) {
        self.flag_opt("flex", FlexFlag);
    }

    /// Optional `[name]` before a type. `[name; 3]` is an array type.
    fn flag_opt(&mut self, name: &str, kind: SyntaxKind) {
        if self.at(LBracket) && self.nth_text(1) == name && self.nth(2) == RBracket {
            let m = self.start();
            self.bump();
            self.bump();
            self.bump();
            m.complete(self, kind);
        }
    }

    /// `ident (:: ident)*`.
    pub(crate) fn path(&mut self) {
        self.path_impl(false);
    }

    /// With `in_import`, a `::` before `{` stays for the import group.
    fn path_impl(&mut self, in_import: bool) {
        let m = self.start();
        self.expect_ident("a path segment");
        while self.at(PathSep) && self.nth(1) != LAngle && !(in_import && self.nth(1) == LBrace) {
            self.bump();
            self.expect_ident("a path segment");
        }
        m.complete(self, Path);
    }

    // ===== Types =====

    /// A right-associative chain of arrow segments. A parenthesized list of
    /// types before `->` denotes the function parameter list. Elsewhere, a
    /// comma makes a structural tuple; `()` is unit and `(T)` groups `T`.
    pub(crate) fn type_(&mut self) {
        stacker::maybe_grow(STACK_RED_ZONE, STACK_GROW, || {
            let Some((seg, _arity)) = self.type_segment() else {
                self.error(format!(
                    "expected a type, found {}",
                    self.current().describe()
                ));
                return;
            };
            if self.at(Arrow) {
                let m = seg.precede(self);
                self.bump();
                self.type_();
                m.complete(self, ArrowType);
            }
        })
    }

    /// One arrow segment: either `( T, U, ... )` or a type atom. Returns
    /// the completed node and the number of types it groups.
    fn type_segment(&mut self) -> Option<(CompletedMarker, usize)> {
        if self.at(LParen) {
            let m = self.start();
            self.bump();
            let mut arity = 0;
            while !self.at(RParen) && !self.at_eof() {
                self.type_();
                arity += 1;
                if !self.at(Comma) {
                    break;
                }
                self.bump();
            }
            self.expect(RParen);
            let done = m.complete(self, ParenTypeList);
            return Some((done, arity));
        }
        if self.at(LBracket) {
            return Some((self.array_type(), 1));
        }
        self.type_atom().map(|m| (m, 1))
    }

    /// Whether a primitive type (`i32`, `bool`, ...; matched by text) is next.
    /// In `char::C`, `char` is a module.
    fn at_prim_type(&self) -> bool {
        PRIM_TYPES.contains(&self.current_text()) && self.nth(1) != PathSep
    }

    /// A primitive type name or a path with optional type arguments.
    fn type_atom(&mut self) -> Option<CompletedMarker> {
        if !self.at_ident_like() {
            return None;
        }
        if self.at_prim_type() {
            let m = self.start();
            self.bump();
            return Some(m.complete(self, PrimType));
        }
        Some(self.path_type())
    }

    /// A named-type reference — a qualified path with optional type
    /// arguments, completed as a `PathType` node. Shared by type atoms,
    /// the `impl` heads, generic bounds, and supertrait references (which
    /// accept the same shape; whether arguments are *admitted* there is
    /// semantics).
    fn path_type(&mut self) -> CompletedMarker {
        let m = self.start();
        self.path();
        if self.at(LAngle) {
            // In type position `<` always opens type arguments.
            self.type_arg_list();
        }
        m.complete(self, PathType)
    }

    /// `<T, _, U>`: one or more types or `_`, with an optional last comma.
    pub(super) fn type_arg_list(&mut self) {
        let m = self.start();
        self.expect(LAngle);
        loop {
            if self.at(Underscore) {
                let hole = self.start();
                self.bump();
                hole.complete(self, InferType);
            } else {
                self.type_();
            }
            if !self.at(Comma) {
                break;
            }
            self.bump();
            if self.at(RAngle) {
                break;
            }
        }
        self.expect(RAngle);
        m.complete(self, TypeArgList);
    }

    /// An array type: `[T; e1, e2, ...]` with one extent per dimension and an
    /// optional last comma. An extent is an expression, `[n]` for a scalable
    /// dimension, `_` for an inferred dimension, or `?` for a dynamic
    /// dimension (its value is then a runtime operand of the constructing
    /// intrinsic), mirroring MLIR's `memref<?x…>`. The grammar accepts any expression so the tree
    /// stays forward-compatible with constant expressions; what an extent
    /// may evaluate to is the elaborator's concern. `[T; ..]` leaves the
    /// extents out altogether.
    fn array_type(&mut self) -> CompletedMarker {
        let m = self.start();
        self.bump();
        self.type_();
        self.expect(Semicolon);
        if self.at(DotDot) {
            let any = self.start();
            self.bump();
            any.complete(self, AnyExtents);
        } else {
            loop {
                self.array_extent();
                if !self.at(Comma) {
                    break;
                }
                self.bump();
                if self.at(RBracket) {
                    break;
                }
            }
        }
        self.expect(RBracket);
        m.complete(self, ArrayType)
    }

    /// One extent position: `?` (a dynamic dimension, kept as a `DynExtent`
    /// node so it never enters the expression grammar), `_` (an `InferExtent`),
    /// `[n]` (a `ScalableExtent`, never a sequence literal), or an expression.
    fn array_extent(&mut self) {
        if self.at(Question) {
            let h = self.start();
            self.bump();
            h.complete(self, DynExtent);
        } else if self.at(Underscore) {
            let h = self.start();
            self.bump();
            h.complete(self, InferExtent);
        } else if self.at(LBracket) {
            let h = self.start();
            self.bump();
            self.expr();
            self.expect(RBracket);
            h.complete(self, ScalableExtent);
        } else {
            self.expr();
        }
    }

    // ===== Patterns =====

    /// A pattern kind with an optional `if` guard.
    pub(crate) fn pattern(&mut self) {
        let m = self.start();
        self.pattern_kind();
        if self.at(IfKw) {
            let g = self.start();
            self.bump();
            self.expr();
            g.complete(self, PatGuard);
        }
        m.complete(self, Pattern);
    }

    pub(crate) fn pattern_kind(&mut self) {
        self.pattern_kind_in(false);
    }

    pub(crate) fn binding_pattern(&mut self) {
        self.pattern_kind_in(true);
    }

    fn pattern_kind_in(&mut self, binding: bool) {
        stacker::maybe_grow(STACK_RED_ZONE, STACK_GROW, || match self.current() {
            LParen => {
                let m = self.start();
                self.bump();
                let mut comma = false;
                let mut count = 0;
                let mut rest = false;
                while !self.at(RParen) && !self.at_eof() {
                    if self.at(DotDot) {
                        self.pat_rest(&mut rest);
                    } else {
                        self.pattern_kind_in(binding);
                    }
                    count += 1;
                    if !self.at(Comma) {
                        break;
                    }
                    comma = true;
                    self.bump();
                }
                self.expect(RParen);
                m.complete(
                    self,
                    if count == 1 && !comma && !rest {
                        ParenPat
                    } else {
                        TuplePat
                    },
                );
            }
            k if binding
                && k.is_ident_like()
                && !matches!(self.nth(1), PathSep | LParen | LBrace | LAngle) =>
            {
                let m = self.start();
                self.path();
                m.complete(self, BindPat);
            }
            Underscore => {
                let m = self.start();
                self.bump();
                m.complete(self, WildcardPat);
            }
            Minus if self.nth(1) == IntLit => {
                let m = self.start();
                self.bump();
                self.bump();
                m.complete(self, ConstPat);
            }
            IntLit | FloatLit | StringLit | CharLit | TrueKw | FalseKw => {
                let m = self.start();
                self.bump();
                m.complete(self, ConstPat);
            }
            k if k.is_ident_like() => self.path_or_bind_pattern(),
            _ => {
                self.error(format!(
                    "expected a pattern, found {}",
                    self.current().describe()
                ));
            }
        })
    }

    /// After a path, `{...}` and `(...)` open constructor patterns. A bare
    /// path is a constructor when it is qualified or starts with an
    /// uppercase letter, and a fresh binding otherwise.
    fn path_or_bind_pattern(&mut self) {
        let m = self.start();
        let single_segment = self.nth(1) != PathSep;
        let first_char_upper = self
            .current_text()
            .chars()
            .next()
            .is_some_and(char::is_uppercase);
        let has_ty_args = self.value_path();
        if self.at(LBrace) {
            self.ctor_pat_args(LBrace, RBrace);
            m.complete(self, CtorPat);
        } else if self.at(LParen) {
            self.ctor_pat_args(LParen, RParen);
            m.complete(self, CtorPat);
        } else if single_segment && !first_char_upper && !has_ty_args {
            m.complete(self, BindPat);
        } else {
            m.complete(self, CtorPat);
        }
    }

    fn pat_rest(&mut self, seen: &mut bool) {
        if *seen {
            self.error("a pattern can contain only one `..`");
        }
        *seen = true;
        let rest = self.start();
        self.bump();
        rest.complete(self, PatRest);
    }

    /// A positional `..` can precede a suffix. In braces it must come last.
    fn ctor_pat_args(&mut self, open: SyntaxKind, close: SyntaxKind) {
        let named = open == LBrace;
        let m = self.start();
        self.expect(open);
        let mut rest = false;
        while !self.at(close) && !self.at_eof() {
            if self.at(DotDot) {
                self.pat_rest(&mut rest);
                if named {
                    if !self.at(close) {
                        self.error("`..` must be the last field in a struct pattern");
                    }
                    break;
                }
            } else {
                let arg = self.start();
                if !named || self.field_label() {
                    self.pattern_kind();
                } else {
                    self.expect_ident("a field name or an index followed by `:`");
                }
                arg.complete(self, PatArg);
            }
            if self.at(Comma) {
                self.bump();
            } else {
                break;
            }
        }
        self.expect(close);
        m.complete(self, PatArgList);
    }

    /// Consume an explicit field label. A bare identifier is shorthand.
    pub(crate) fn field_label(&mut self) -> bool {
        if (self.at_ident_like() || self.at(IntLit)) && self.nth(1) == Colon {
            if self.at(IntLit) {
                let index = self.current_text();
                if !index.bytes().all(|b| b.is_ascii_digit())
                    || (index.len() > 1 && index.starts_with('0'))
                {
                    self.error(
                        "a tuple field index must be a decimal integer without leading zeros",
                    );
                }
            }
            self.bump();
            self.bump();
            true
        } else {
            false
        }
    }
}
