//! Lowering of the lossless CST to the JSON encoding of the surface AST.
//!
//! Encoding conventions:
//!
//! * sum types: `{"tag": "Ctor", "contents": ...}` with a bare value for a
//!   single field, an array for several, and no `contents` key for nullary
//!   constructors in mixed sums;
//! * all-nullary sums are plain strings (`"Public"`, `"Add"`);
//! * single-constructor records are plain objects keyed by field name;
//! * tuples are arrays, an optional value is `null` or the value;
//! * spans are `{"spanValue": v, "spanStartOffset": n, "spanEndOffset": n}`
//!   with *character* offsets.
//!
//! Record fields carry a trailing visibility string: named fields are
//! `[name, type, is_field, vis]` quads and unnamed fields `[type, is_field,
//! vis]` triples, with `vis` either `"Public"` or `"Private"`.

use serde_json::{Number, Value, json};

use crate::import::import_bindings;
use crate::kind::{ResolvedNode, ResolvedToken, SyntaxKind, SyntaxKind::*};
use crate::literal::{unescape_char, unescape_string};
use crate::source::CharMap;

pub fn prog_to_json(root: &ResolvedNode, map: &CharMap) -> Value {
    assert_eq!(root.kind(), SourceFile, "expected a SourceFile root");
    let e = Emitter { map };
    Value::Array(root.children().map(|stmt| e.stmt(stmt)).collect())
}

struct Emitter<'m> {
    map: &'m CharMap,
}

// ===== small helpers =====

fn tagged0(tag: &str) -> Value {
    json!({ "tag": tag })
}

fn tagged(tag: &str, contents: Value) -> Value {
    json!({ "tag": tag, "contents": contents })
}

fn tokens(node: &ResolvedNode) -> impl Iterator<Item = &ResolvedToken> {
    node.children_with_tokens()
        .filter_map(|el| el.as_token().copied())
        .filter(|t| !t.kind().is_trivia())
}

fn nodes(node: &ResolvedNode) -> impl Iterator<Item = &ResolvedNode> {
    node.children()
}

fn child_node(node: &ResolvedNode, kind: SyntaxKind) -> Option<&ResolvedNode> {
    node.children().find(|n| n.kind() == kind)
}

fn is_ident_like(kind: SyntaxKind) -> bool {
    kind.is_ident_like()
}

/// A field label, including the implicit label in `Point { x }`.
pub fn ctor_field(arg: &ResolvedNode) -> &ResolvedToken {
    tokens(arg).next().unwrap_or_else(|| {
        let var = child_node(arg, VarExpr).expect("field shorthand");
        let path = child_node(var, Path).expect("shorthand variable");
        tokens(path).next().expect("field name")
    })
}

/// Field visibility as the all-nullary-sum string encoding.
fn visibility_str(field: &ResolvedNode) -> &'static str {
    if child_node(field, VisFlag).is_some() {
        "Public"
    } else {
        "Private"
    }
}

fn is_expr_kind(kind: SyntaxKind) -> bool {
    matches!(
        kind,
        BlockExpr
            | ParenExpr
            | TupleExpr
            | SeqLitExpr
            | WhileExpr
            | IfExpr
            | LetExpr
            | MatchExpr
            | RegionalExpr
            | AsyncExpr
            | LambdaExpr
            | BinExpr
            | PrefixExpr
            | CastExpr
            | CallExpr
            | AccessChain
            | AssignExpr
            | LiteralExpr
            | VarExpr
            | FuncCallExpr
            | CtorCallExpr
    )
}

fn is_type_kind(kind: SyntaxKind) -> bool {
    matches!(
        kind,
        PrimType | PathType | ArrowType | ParenTypeList | ArrayType
    )
}

fn expr_children(node: &ResolvedNode) -> impl Iterator<Item = &ResolvedNode> {
    node.children().filter(|n| is_expr_kind(n.kind()))
}

/// The defining name of an item introduced by a contextual keyword (which
/// lexes as a plain `Ident`): the first ident-like token after the `Ident`
/// spelled `intro`. (`pub trait trait` names a trait `trait`: PubKw is
/// ident-like but not Ident-kind, so the introducer scan skips it.)
fn name_after_text<'n>(node: &'n ResolvedNode, intro: &str) -> &'n ResolvedToken {
    let mut seen_intro = false;
    for t in tokens(node) {
        if !seen_intro && t.kind() == Ident && t.text() == intro {
            seen_intro = true;
        } else if seen_intro && is_ident_like(t.kind()) {
            return t;
        }
    }
    panic!("missing name token in {:?}", node.kind())
}

impl Emitter<'_> {
    fn char_span(&self, node: &ResolvedNode) -> (u64, u64) {
        let range = node.text_range();
        let (s, e) = self
            .map
            .char_span((range.start().into(), range.end().into()));
        (s as u64, e as u64)
    }

    fn with_node_span(&self, node: &ResolvedNode, value: Value) -> Value {
        let (start, end) = self.char_span(node);
        json!({
            "spanValue": value,
            "spanStartOffset": start,
            "spanEndOffset": end,
        })
    }

    fn with_token_span(&self, token: &ResolvedToken, value: Value) -> Value {
        let range = token.text_range();
        let (start, end) = self
            .map
            .char_span((range.start().into(), range.end().into()));
        json!({
            "spanValue": value,
            "spanStartOffset": start,
            "spanEndOffset": end,
        })
    }

    // ===== statements =====

    fn stmt(&self, node: &ResolvedNode) -> Value {
        let inner = match node.kind() {
            FnStmt => self.fn_stmt(node),
            StructStmt => self.record_stmt(node, "StructKind"),
            EnumStmt => self.record_stmt(node, "EnumKind"),
            ModStmt => self.mod_stmt(node),
            ExternTrampolineStmt => self.extern_stmt(node),
            ExternSourceStmt => self.extern_source_stmt(node),
            TransformStmt => self.transform_stmt(node),
            ImportStmt => self.import_stmt(node),
            ImplStmt => self.impl_stmt(node),
            TraitStmt => self.trait_stmt(node),
            k => unreachable!("unexpected statement node {k:?}"),
        };
        tagged("SpannedStmt", self.with_node_span(node, inner))
    }

    fn visibility(&self, node: &ResolvedNode) -> Value {
        let public = tokens(node).any(|t| t.kind() == PubKw);
        Value::String(if public { "Public" } else { "Private" }.into())
    }

    /// The defining name: the first identifier-like direct token after the
    /// introducing keyword.
    fn name_after<'n>(&self, node: &'n ResolvedNode, kw: SyntaxKind) -> &'n ResolvedToken {
        let mut seen_kw = false;
        for t in tokens(node) {
            if t.kind() == kw {
                seen_kw = true;
            } else if seen_kw && is_ident_like(t.kind()) {
                return t;
            }
        }
        panic!("missing name token in {:?}", node.kind())
    }

    fn generic_params(&self, node: &ResolvedNode) -> Value {
        let Some(list) = child_node(node, GenericParamList) else {
            return json!([]);
        };
        Value::Array(
            nodes(list)
                .filter(|n| n.kind() == GenericParam)
                .map(|param| {
                    let name = tokens(param)
                        .find(|t| is_ident_like(t.kind()))
                        .expect("generic parameter name");
                    let bounds: Vec<Value> = nodes(param)
                        .filter(|n| n.kind() == PathType)
                        .map(|p| self.type_(p))
                        .collect();
                    json!([name.text(), bounds])
                })
                .collect(),
        )
    }

    fn fn_stmt(&self, node: &ResolvedNode) -> Value {
        let body = expr_children(node).last().map(|b| self.expr(b));
        let ret = child_node(node, RetType).map(|r| {
            let flex = child_node(r, FlexFlag).is_some();
            let ty = nodes(r)
                .find(|n| is_type_kind(n.kind()))
                .expect("return type");
            json!([self.type_(ty), flex])
        });
        let params = child_node(node, ParamList).map_or_else(
            || json!([]),
            |list| {
                Value::Array(
                    nodes(list)
                        .filter(|n| n.kind() == Param)
                        .map(|param| {
                            let name = tokens(param)
                                .find(|t| is_ident_like(t.kind()))
                                .expect("parameter name");
                            let flex = child_node(param, FlexFlag).is_some();
                            let ty = nodes(param)
                                .find(|n| is_type_kind(n.kind()))
                                .expect("parameter type");
                            json!([name.text(), self.type_(ty), flex])
                        })
                        .collect(),
                )
            },
        );
        let foreign_body = tokens(node)
            .find(|t| t.kind() == RawMlirLiteral)
            .map(|t| Value::String(t.text().into()));
        let function = json!({
            "funcVisibility": self.visibility(node),
            "funcName": self.name_after(node, FnKw).text(),
            "funcGenerics": self.generic_params(node),
            "funcParams": params,
            "funcReturnType": ret,
            "funcIsRegional": tokens(node).any(|t| t.kind() == RegionalKw),
            "funcBody": body,
            "funcForeignBody": foreign_body,
        });
        tagged("FunctionStmt", function)
    }

    fn named_fields(&self, named: &ResolvedNode) -> Value {
        let fields: Vec<Value> = nodes(named)
            .filter(|n| n.kind() == NamedField)
            .map(|f| {
                // A `pub` marker is nested inside a VisFlag node, so the
                // direct-token scan below still finds the real field name
                // (which may itself be spelled `pub`).
                let name = tokens(f)
                    .find(|t| is_ident_like(t.kind()))
                    .expect("field name");
                let flag = child_node(f, FieldFlag).is_some();
                let vis = visibility_str(f);
                let ty = nodes(f)
                    .find(|n| is_type_kind(n.kind()))
                    .expect("field type");
                self.with_node_span(f, json!([name.text(), self.type_(ty), flag, vis]))
            })
            .collect();
        tagged("Named", Value::Array(fields))
    }

    fn record_stmt(&self, node: &ResolvedNode, kind: &str) -> Value {
        let intro = if kind == "StructKind" {
            StructKw
        } else {
            EnumKw
        };
        let cap = child_node(node, Capability)
            .and_then(|c| tokens(c).find(|t| is_ident_like(t.kind()) || t.kind() == RegionalKw))
            .map_or("Shared", |t| match t.text() {
                "shared" => "Shared",
                "value" => "Value",
                "flex" => "Flex",
                "rigid" => "Rigid",
                "field" => "Field",
                "regional" => "Regional",
                other => unreachable!("unexpected capability {other}"),
            });
        let fields = if let Some(named) = child_node(node, NamedFields) {
            self.named_fields(named)
        } else if let Some(unnamed) = child_node(node, UnnamedFields) {
            let fields: Vec<Value> = nodes(unnamed)
                .filter(|n| n.kind() == UnnamedField)
                .map(|f| {
                    let flag = child_node(f, FieldFlag).is_some();
                    let vis = visibility_str(f);
                    let ty = nodes(f)
                        .find(|n| is_type_kind(n.kind()))
                        .expect("field type");
                    self.with_node_span(f, json!([self.type_(ty), flag, vis]))
                })
                .collect();
            tagged("Unnamed", Value::Array(fields))
        } else if child_node(node, VariantList).is_none() {
            if nodes(node).filter(|n| n.kind() == AttrList).any(|a| {
                tokens(a)
                    .find(|t| is_ident_like(t.kind()))
                    .is_some_and(|t| t.text() == "ffi")
            }) {
                tagged0("Opaque")
            } else {
                tagged0("Unit")
            }
        } else {
            let list = child_node(node, VariantList).expect("variant list");
            let variants: Vec<Value> = nodes(list)
                .filter(|n| n.kind() == Variant)
                .map(|v| {
                    let name = tokens(v)
                        .find(|t| is_ident_like(t.kind()))
                        .expect("variant name");
                    let fields = if let Some(named) = child_node(v, NamedFields) {
                        self.named_fields(named)
                    } else if tokens(v).any(|t| t.kind() == LParen) {
                        let tys = nodes(v)
                            .filter(|n| is_type_kind(n.kind()))
                            .map(|t| self.type_(t))
                            .collect();
                        tagged("Unnamed", Value::Array(tys))
                    } else {
                        tagged0("Unit")
                    };
                    self.with_node_span(v, json!([name.text(), fields]))
                })
                .collect();
            tagged("Variants", Value::Array(variants))
        };
        let record = json!({
            "recordName": self.name_after(node, intro).text(),
            "recordTyParams": self.generic_params(node),
            "recordFields": fields,
            "recordKind": kind,
            "recordVisibility": self.visibility(node),
            "recordDefaultCap": cap,
        });
        tagged("RecordStmt", record)
    }

    fn mod_stmt(&self, node: &ResolvedNode) -> Value {
        let name = self.name_after(node, ModKw);
        tagged("ModStmt", json!([self.visibility(node), name.text()]))
    }

    /// An import encodes as the `[name, path]` pair of each binding.
    fn import_stmt(&self, node: &ResolvedNode) -> Value {
        let bindings = import_bindings(node)
            .iter()
            .map(|binding| {
                let (basename, prefix) = binding.path.split_last().expect("non-empty path");
                let segments: Vec<&str> = prefix.iter().map(|t| t.text()).collect();
                json!([
                    binding.name.text(),
                    { "pathBasename": basename.text(), "pathSegments": segments },
                ])
            })
            .collect();
        tagged("ImportStmt", Value::Array(bindings))
    }

    fn impl_stmt(&self, node: &ResolvedNode) -> Value {
        // Two direct PathType heads iff the `for` separator was parsed: the
        // first is then the trait reference, the second the target.
        let mut heads = nodes(node).filter(|n| n.kind() == PathType);
        let first = heads.next().expect("impl target type");
        let second = heads.next();
        let (trait_ref, target) = match second {
            Some(second) => (Some(first), second),
            None => (None, first),
        };
        let members: Vec<Value> = nodes(node)
            .filter(|n| n.kind() == FnStmt)
            .map(|f| self.with_node_span(f, self.fn_stmt(f)))
            .collect();
        tagged(
            "ImplStmt",
            json!({
                "implGenerics": self.generic_params(node),
                "implTrait": trait_ref.map_or(Value::Null, |t| self.type_(t)),
                "implTarget": self.type_(target),
                "implMembers": members,
                "implConsts": self.assoc_consts(node),
                "implTypes": self.assoc_types(node),
            }),
        )
    }

    /// The `const NAME: Type (= expr)?;` members of a trait or impl body,
    /// each spanned; `constValue` is `null` for a trait const without a
    /// default value.
    fn assoc_consts(&self, node: &ResolvedNode) -> Value {
        nodes(node)
            .filter(|n| n.kind() == ConstStmt)
            .map(|c| {
                let name = name_after_text(c, "const");
                let ty = nodes(c)
                    .find(|n| is_type_kind(n.kind()))
                    .expect("const type");
                let value = expr_children(c).next().map(|e| self.expr(e));
                self.with_node_span(
                    c,
                    json!({
                        "constVisibility": self.visibility(c),
                        "constName": name.text(),
                        "constType": self.type_(ty),
                        "constValue": value,
                    }),
                )
            })
            .collect()
    }

    /// The `type Name (= Type)?;` members of a trait or impl body, each
    /// spanned; `typeValue` is `null` for a trait type without a default.
    fn assoc_types(&self, node: &ResolvedNode) -> Value {
        nodes(node)
            .filter(|n| n.kind() == AssocTypeStmt)
            .map(|t| {
                let name = name_after_text(t, "type");
                let value = nodes(t)
                    .find(|n| is_type_kind(n.kind()))
                    .map(|ty| self.type_(ty));
                self.with_node_span(
                    t,
                    json!({
                        "typeVisibility": self.visibility(t),
                        "typeName": name.text(),
                        "typeValue": value,
                    }),
                )
            })
            .collect()
    }

    fn trait_stmt(&self, node: &ResolvedNode) -> Value {
        let name = name_after_text(node, "trait");
        // Supertrait references are path types, emitted exactly like the
        // `impl` trait head so both spellings share one JSON shape.
        let supers: Vec<Value> = nodes(node)
            .filter(|n| n.kind() == PathType)
            .map(|p| self.type_(p))
            .collect();
        let members: Vec<Value> = nodes(node)
            .filter(|n| n.kind() == FnStmt)
            .map(|f| self.with_node_span(f, self.fn_stmt(f)))
            .collect();
        tagged(
            "TraitStmt",
            json!({
                "traitVisibility": self.visibility(node),
                "traitName": name.text(),
                "traitGenerics": self.generic_params(node),
                "traitSupers": supers,
                "traitMembers": members,
                "traitConsts": self.assoc_consts(node),
                "traitTypes": self.assoc_types(node),
            }),
        )
    }

    fn extern_stmt(&self, node: &ResolvedNode) -> Value {
        let mut strings = tokens(node).filter(|t| t.kind() == StringLit);
        let abi = unescape_string(strings.next().expect("ABI string").text());
        let sym = unescape_string(strings.next().expect("symbol string").text());
        let func = child_node(node, Path).expect("trampoline target path");
        let ty_args: Vec<Value> = child_node(node, TypeArgList)
            .map(|l| {
                nodes(l)
                    .filter(|n| is_type_kind(n.kind()))
                    .map(|t| self.type_(t))
                    .collect()
            })
            .unwrap_or_default();
        json!({
            "tag": "ExternTrampolineStmt",
            "etsName": sym,
            "etsABI": abi,
            "etsFunc": self.path(func),
            "etsFuncTyArgs": ty_args,
        })
    }

    fn transform_stmt(&self, node: &ResolvedNode) -> Value {
        let body = tokens(node)
            .find(|token| token.kind() == RawMlirLiteral)
            .expect("transform body");
        tagged("TransformStmt", Value::String(body.text().into()))
    }

    /// `extern "rust" [{ ... }];` — the ABI string and the opaque source.
    fn extern_source_stmt(&self, node: &ResolvedNode) -> Value {
        let abi = unescape_string(
            tokens(node)
                .find(|t| t.kind() == StringLit)
                .expect("ABI string")
                .text(),
        );
        let body = tokens(node)
            .find(|t| t.kind() == RawMlirLiteral)
            .expect("source body");
        tagged("ExternSourceStmt", json!([abi, body.text()]))
    }

    // ===== paths and types =====

    fn path(&self, node: &ResolvedNode) -> Value {
        // A type argument list can split a call path into two nodes.
        let segments: Vec<&str> = std::iter::once(node)
            .chain(nodes(node))
            .filter(|n| n.kind() == Path)
            .flat_map(tokens)
            .filter(|t| is_ident_like(t.kind()))
            .map(|t| t.text())
            .collect();
        let (basename, prefix) = segments.split_last().expect("non-empty path");
        json!({ "pathBasename": basename, "pathSegments": prefix })
    }

    fn type_(&self, node: &ResolvedNode) -> Value {
        let inner = match node.kind() {
            PrimType => prim_type(tokens(node).next().expect("prim type token").text()),
            PathType => {
                let path = child_node(node, Path).expect("type path");
                let args: Vec<Value> = child_node(node, TypeArgList)
                    .map(|l| {
                        nodes(l)
                            .filter(|n| is_type_kind(n.kind()))
                            .map(|t| self.type_(t))
                            .collect()
                    })
                    .unwrap_or_default();
                tagged("TypeExpr", json!([self.path(path), args]))
            }
            ArrowType => {
                let mut children = nodes(node).filter(|n| is_type_kind(n.kind()));
                let lhs = children.next().expect("arrow lhs");
                let rhs = children.next().expect("arrow rhs");
                let args: Vec<Value> = if lhs.kind() == ParenTypeList {
                    nodes(lhs)
                        .filter(|n| is_type_kind(n.kind()))
                        .map(|t| self.type_(t))
                        .collect()
                } else {
                    vec![self.type_(lhs)]
                };
                tagged("TypeArrow", json!([args, self.type_(rhs)]))
            }
            ParenTypeList => {
                let fields: Vec<_> = nodes(node).filter(|n| is_type_kind(n.kind())).collect();
                if fields.len() == 1 && !tokens(node).any(|t| t.kind() == Comma) {
                    return self.type_(fields[0]);
                }
                if fields.is_empty() {
                    tagged0("TypeUnit")
                } else {
                    tagged(
                        "TypeTuple",
                        Value::Array(fields.into_iter().map(|f| self.type_(f)).collect()),
                    )
                }
            }
            ArrayType => {
                let elem = nodes(node)
                    .find(|n| is_type_kind(n.kind()))
                    .expect("array element type");
                // A `?` extent (dynamic dimension) projects as `null`, the
                // same convention as `_` in a type argument list. An inferred
                // dimension has its own tag: runtime `?` and inference `_`
                // must not become indistinguishable in the AST projection.
                if node.children().any(|n| n.kind() == AnyExtents) {
                    return tagged(
                        "TypeArray",
                        json!([self.type_(elem), tagged0("AnyExtents")]),
                    );
                }
                let extents: Vec<Value> = node
                    .children()
                    .filter(|n| {
                        is_expr_kind(n.kind()) || matches!(n.kind(), DynExtent | InferExtent)
                    })
                    .map(|n| {
                        if n.kind() == DynExtent {
                            Value::Null
                        } else if n.kind() == InferExtent {
                            tagged0("InferExtent")
                        } else {
                            self.expr(n)
                        }
                    })
                    .collect();
                tagged("TypeArray", json!([self.type_(elem), extents]))
            }
            k => unreachable!("unexpected type node {k:?}"),
        };
        tagged("TypeSpanned", self.with_node_span(node, inner))
    }

    // ===== patterns =====

    fn pattern(&self, node: &ResolvedNode) -> Value {
        let kind = nodes(node)
            .find(|n| {
                matches!(
                    n.kind(),
                    WildcardPat | BindPat | CtorPat | ConstPat | TuplePat | ParenPat
                )
            })
            .expect("pattern kind");
        let guard = child_node(node, PatGuard)
            .map(|g| self.expr(expr_children(g).next().expect("guard expression")));
        json!({
            "patKind": self.pattern_kind(kind),
            "patGuard": guard,
        })
    }

    fn pattern_kind(&self, node: &ResolvedNode) -> Value {
        match node.kind() {
            WildcardPat => tagged0("WildcardPat"),
            PatRest => tagged0("RestPat"),
            TuplePat => tagged(
                "TuplePat",
                Value::Array(nodes(node).map(|p| self.pattern_kind(p)).collect()),
            ),
            ParenPat => self.pattern_kind(nodes(node).next().expect("grouped pattern")),
            ConstPat => {
                let mut parts = tokens(node);
                let token = parts.next().expect("constant token");
                let value = if token.kind() == Minus {
                    let magnitude = int_value(parts.next().expect("integer after minus").text());
                    let signed = match magnitude {
                        Value::Number(number) => {
                            let text = number.to_string();
                            let text = if text == "0" {
                                text
                            } else {
                                format!("-{text}")
                            };
                            Value::Number(Number::from_string_unchecked(text))
                        }
                        Value::String(radix) => Value::String(format!("-{radix}")),
                        _ => unreachable!("integer literal value"),
                    };
                    tagged("ConstInt", signed)
                } else {
                    self.constant(token)
                };
                tagged("ConstPat", value)
            }
            BindPat => {
                let path = child_node(node, Path).expect("binding path");
                let name = tokens(path).next().expect("binding name");
                tagged("BindPat", Value::String(name.text().into()))
            }
            CtorPat => {
                let (args, rest, named) = match child_node(node, PatArgList) {
                    None => (Vec::new(), None, false),
                    Some(list) => {
                        let named = tokens(list).next().is_some_and(|t| t.kind() == LBrace);
                        let rest = nodes(list).position(|n| n.kind() == PatRest);
                        let args = nodes(list)
                            .filter(|n| n.kind() == PatArg)
                            .map(|arg| self.pat_arg(arg))
                            .collect();
                        (args, rest, named)
                    }
                };
                json!({
                    "tag": "CtorPat",
                    "patCtorPath": self.path(node),
                    "patCtorTyArgs": self.type_args(node),
                    "patCtorArgs": args,
                    "patCtorHasEllipsis": rest.is_some(),
                    "patCtorRestIndex": rest,
                    "patCtorHasArgs": child_node(node, PatArgList).is_some(),
                    "patCtorIsNamed": named,
                })
            }
            k => unreachable!("unexpected pattern node {k:?}"),
        }
    }

    fn pat_arg(&self, node: &ResolvedNode) -> Value {
        let field = tokens(node)
            .find(|t| is_ident_like(t.kind()) || t.kind() == IntLit)
            .map(|t| t.text());
        let kind = nodes(node).find(|n| {
            matches!(
                n.kind(),
                WildcardPat | BindPat | CtorPat | ConstPat | TuplePat | ParenPat
            )
        });
        let kind_json = match kind {
            Some(k) => self.pattern_kind(k),
            // `{ x }` shorthand binds the field to a variable of the same
            // name.
            None => tagged(
                "BindPat",
                Value::String(field.expect("shorthand field name").into()),
            ),
        };
        json!({
            "patCtorArgField": field,
            "patCtorArgKind": kind_json,
        })
    }

    // ===== expressions =====

    fn expr(&self, node: &ResolvedNode) -> Value {
        let inner = match node.kind() {
            ParenExpr => {
                // Parentheses are transparent in the AST.
                return self.expr(expr_children(node).next().expect("inner expression"));
            }
            TupleExpr => tagged(
                "Tuple",
                Value::Array(expr_children(node).map(|e| self.expr(e)).collect()),
            ),
            SeqLitExpr => tagged(
                "SeqLit",
                Value::Array(expr_children(node).map(|e| self.expr(e)).collect()),
            ),
            LiteralExpr => {
                let token = tokens(node).next().expect("literal token");
                tagged("ConstExpr", self.constant(token))
            }
            BlockExpr => {
                let exprs: Vec<Value> = expr_children(node).map(|e| self.expr(e)).collect();
                tagged("ExprSeq", Value::Array(exprs))
            }
            IfExpr => {
                let mut parts = expr_children(node).map(|e| self.expr(e));
                let cond = parts.next().expect("condition");
                let then = parts.next().expect("then branch");
                // A missing `else` desugars to an empty (unit) block.
                let other = parts
                    .next()
                    .unwrap_or_else(|| tagged("ExprSeq", Value::Array(Vec::new())));
                tagged("If", json!([cond, then, other]))
            }
            LetExpr => {
                let flex = child_node(node, FlexFlag).is_some();
                let ty = nodes(node)
                    .find(|n| is_type_kind(n.kind()))
                    .map(|t| json!([self.type_(t), flex]));
                let value = expr_children(node).last().expect("bound value");
                if let Some(pat) = child_node(node, Pattern) {
                    tagged(
                        "LetPattern",
                        json!([self.pattern(pat), ty, self.expr(value)]),
                    )
                } else {
                    let name = self.let_name(node).expect("let binding name");
                    tagged(
                        "Let",
                        json!([
                            self.with_token_span(name, Value::String(name.text().into())),
                            ty,
                            self.expr(value)
                        ]),
                    )
                }
            }
            WhileExpr => {
                let bindings: Vec<_> = nodes(node)
                    .filter(|n| n.kind() == WhileBinding)
                    .map(|binding| {
                        let name = tokens(binding)
                            .find(|t| t.kind().is_ident_like())
                            .expect("state name");
                        let initial = expr_children(binding).next().expect("state initializer");
                        json!([name.text(), self.expr(initial)])
                    })
                    .collect();
                let mut children = expr_children(node);
                let condition = self.expr(children.next().expect("while condition"));
                let body = self.expr(children.next().expect("while body"));
                tagged("While", json!([bindings, condition, body]))
            }
            MatchExpr => {
                let scrutinee = expr_children(node).next().expect("scrutinee");
                let arms: Vec<Value> = nodes(node)
                    .filter(|n| n.kind() == MatchArm)
                    .map(|arm| {
                        let pat = child_node(arm, Pattern).expect("arm pattern");
                        let body = expr_children(arm).next().expect("arm body");
                        json!([self.pattern(pat), self.expr(body)])
                    })
                    .collect();
                tagged("Match", json!([self.expr(scrutinee), arms]))
            }
            AsyncExpr => {
                let body = expr_children(node).next().expect("async body");
                tagged("AsyncExpr", self.expr(body))
            }
            RegionalExpr => {
                let body = expr_children(node).next().expect("regional body");
                tagged("RegionalExpr", self.expr(body))
            }
            LambdaExpr => {
                let params: Vec<Value> = child_node(node, LambdaParamList)
                    .map(|list| {
                        nodes(list)
                            .filter(|n| n.kind() == LambdaParam)
                            .map(|param| {
                                let name = tokens(param)
                                    .find(|t| is_ident_like(t.kind()))
                                    .expect("lambda parameter name");
                                let ty = nodes(param)
                                    .find(|n| is_type_kind(n.kind()))
                                    .map(|t| self.type_(t));
                                json!([name.text(), ty])
                            })
                            .collect()
                    })
                    .unwrap_or_default();
                let ret = child_node(node, RetType)
                    .map(|r| self.type_(nodes(r).find(|n| is_type_kind(n.kind())).expect("ret")));
                let body = expr_children(node).last().expect("lambda body");
                tagged(
                    "Lambda",
                    json!({ "args": params, "body": self.expr(body), "retTy": ret }),
                )
            }
            BinExpr => {
                let op = bin_expr_op_name(node).expect("binary operator");
                let mut operands = expr_children(node).map(|e| self.expr(e));
                let lhs = operands.next().expect("lhs");
                let rhs = operands.next().expect("rhs");
                tagged("BinOpExpr", json!([op, lhs, rhs]))
            }
            PrefixExpr => {
                let op = tokens(node)
                    .find_map(|t| match t.kind() {
                        Minus => Some("Negate"),
                        Bang => Some("Not"),
                        _ => None,
                    })
                    .expect("unary operator");
                let operand = expr_children(node).next().expect("operand");
                tagged("UnaryOpExpr", json!([op, self.expr(operand)]))
            }
            CastExpr => {
                let operand = expr_children(node).next().expect("cast operand");
                let ty = nodes(node)
                    .find(|n| is_type_kind(n.kind()))
                    .expect("cast type");
                tagged("Cast", json!([self.type_(ty), self.expr(operand)]))
            }
            CallExpr => {
                let callee = expr_children(node).next().expect("callee");
                let args: Vec<Value> = child_node(node, ArgList)
                    .map(|l| expr_children(l).map(|e| self.expr(e)).collect())
                    .unwrap_or_default();
                tagged("CallExpr", json!([self.expr(callee), args]))
            }
            AccessChain => {
                let base = expr_children(node).next().expect("access base");
                let accesses = self.access_segs(node);
                tagged("AccessChain", json!([self.expr(base), accesses]))
            }
            AssignExpr => {
                let mut operands = expr_children(node).map(|e| self.expr(e));
                let lhs = operands.next().expect("assignment target");
                let rhs = operands.next().expect("assignment value");
                let access = self.access_segs(node);
                let access = access.first().cloned().expect("assignment field");
                tagged("Assign", json!([lhs, access, rhs]))
            }
            VarExpr => {
                let path = child_node(node, Path).expect("variable path");
                tagged("Var", self.path(path))
            }
            FuncCallExpr => {
                let args: Vec<Value> = child_node(node, ArgList)
                    .map(|l| expr_children(l).map(|e| self.expr(e)).collect())
                    .unwrap_or_default();
                let call = json!({
                    "funcCallName": self.path(node),
                    "funcCallTyArgs": self.type_args(node),
                    "funcCallArgs": args,
                });
                tagged("FuncCallExpr", call)
            }
            CtorCallExpr => {
                let args: Vec<Value> = child_node(node, CtorArgList)
                    .map(|l| {
                        nodes(l)
                            .filter(|n| n.kind() == CtorArg)
                            .map(|arg| {
                                let field = ctor_field(arg).text();
                                let value = expr_children(arg).next().expect("argument value");
                                json!([field, self.expr(value)])
                            })
                            .collect()
                    })
                    .unwrap_or_default();
                let call = json!({
                    "ctorName": self.path(node),
                    "ctorHasBraces": child_node(node, CtorArgList).is_some(),
                    "ctorTyArgs": self.type_args(node),
                    "ctorArgs": args,
                });
                tagged("CtorCallExpr", call)
            }
            k => unreachable!("unexpected expression node {k:?}"),
        };
        tagged("SpannedExpr", self.with_node_span(node, inner))
    }

    /// The binding name token of a `let`: the first identifier-like direct
    /// token after the `let` keyword.
    fn let_name<'n>(&self, node: &'n ResolvedNode) -> Option<&'n ResolvedToken> {
        let mut seen_let = false;
        for t in tokens(node) {
            if t.kind() == LetKw {
                seen_let = true;
            } else if seen_let && is_ident_like(t.kind()) {
                return Some(t);
            }
        }
        None
    }

    /// `<T, _, U>` arguments on a path-based expression; `_` becomes `null`
    /// (the type is a list of optional types).
    fn type_args(&self, node: &ResolvedNode) -> Value {
        let Some(list) = child_node(node, TypeArgList) else {
            return json!([]);
        };
        Value::Array(
            nodes(list)
                .filter(|n| is_type_kind(n.kind()) || n.kind() == InferType)
                .map(|n| {
                    if n.kind() == InferType {
                        Value::Null
                    } else {
                        self.type_(n)
                    }
                })
                .collect(),
        )
    }

    /// Flatten the `AccessSeg` children into the list of accesses.
    /// A fused float token like `0.1` contributes two numeric accesses.
    fn access_segs(&self, node: &ResolvedNode) -> Vec<Value> {
        let mut out = Vec::new();
        for seg in nodes(node).filter(|n| n.kind() == AccessSeg) {
            for t in tokens(seg) {
                match t.kind() {
                    Dot | Arrow => {}
                    IntLit => out.push(tagged("Unnamed", int_value(t.text()))),
                    FloatLit => {
                        for part in t.text().split('.') {
                            out.push(tagged("Unnamed", int_value(part)));
                        }
                    }
                    k if is_ident_like(k) => {
                        out.push(tagged("Named", Value::String(t.text().into())))
                    }
                    k => unreachable!("unexpected access token {k:?}"),
                }
            }
        }
        out
    }

    fn constant(&self, token: &ResolvedToken) -> Value {
        match token.kind() {
            IntLit => tagged("ConstInt", int_value(token.text())),
            // "ConstDouble" is the JSON wire tag for a float literal in the
            // surface-AST encoding; keep it stable for consumers of the JSON.
            FloatLit => tagged("ConstDouble", json_number(&token.text().replace('_', ""))),
            StringLit => tagged("ConstString", Value::String(unescape_string(token.text()))),
            CharLit => tagged(
                "ConstChar",
                Value::Number(Number::from(unescape_char(token.text()) as u32)),
            ),
            TrueKw => tagged("ConstBool", Value::Bool(true)),
            FalseKw => tagged("ConstBool", Value::Bool(false)),
            k => unreachable!("unexpected constant token {k:?}"),
        }
    }
}

/// A decimal literal without separators as a JSON number. The digits stay
/// exact (serde_json's `arbitrary_precision` feature), but a JSON number cannot
/// have leading zeros.
fn json_number(text: &str) -> Value {
    let digits = text.trim_start_matches('0');
    let number = if digits.starts_with(|c: char| c.is_ascii_digit()) {
        digits.to_owned()
    } else {
        format!("0{digits}")
    };
    Value::Number(Number::from_string_unchecked(number))
}

/// An integer literal as a JSON value: plain decimals are numbers (arbitrary
/// precision); radix forms keep their spelling as a string, losslessly.
fn int_value(text: &str) -> Value {
    let plain = text.replace('_', "");
    if plain.bytes().all(|b| b.is_ascii_digit()) {
        json_number(&plain)
    } else {
        Value::String(plain)
    }
}

fn binary_op_name(kind: SyntaxKind) -> Option<&'static str> {
    Some(match kind {
        Plus => "Add",
        Minus => "Sub",
        Star => "Mul",
        Slash => "Div",
        Percent => "Mod",
        LAngle => "Lt",
        RAngle => "Gt",
        LtEq => "Lte",
        GtEq => "Gte",
        EqEq => "Equ",
        BangEq => "Neq",
        AmpAmp => "And",
        PipePipe => "Or",
        Amp => "BitAnd",
        Pipe => "BitOr",
        Caret => "BitXor",
        _ => return None,
    })
}

/// The operator name of a `BinExpr` node. Shifts have no token of their
/// own — the parser glues two adjacent angle tokens — so a pair of
/// operator tokens reads as the shift, and a single token maps directly.
fn bin_expr_op_name(node: &ResolvedNode) -> Option<&'static str> {
    let mut ops = tokens(node).filter_map(|t| Some((t.kind(), binary_op_name(t.kind())?)));
    let (first_kind, first) = ops.next()?;
    match (first_kind, ops.next()) {
        (LAngle, Some((LAngle, _))) => Some("Shl"),
        (RAngle, Some((RAngle, _))) => Some("Shr"),
        _ => Some(first),
    }
}

fn prim_type(text: &str) -> Value {
    fn integral(tag: &str, width: u16) -> Value {
        tagged("TypeIntegral", tagged(tag, json!(width)))
    }
    fn ieee(width: u16) -> Value {
        tagged("TypeFP", tagged("IEEEFloat", json!(width)))
    }
    match text {
        "i8" => integral("Signed", 8),
        "i16" => integral("Signed", 16),
        "i32" => integral("Signed", 32),
        "i64" => integral("Signed", 64),
        "i128" => integral("Signed", 128),
        "u8" => integral("Unsigned", 8),
        "u16" => integral("Unsigned", 16),
        "u32" => integral("Unsigned", 32),
        "u64" => integral("Unsigned", 64),
        "u128" => integral("Unsigned", 128),
        "f16" => ieee(16),
        "f32" => ieee(32),
        "f64" => ieee(64),
        "bfloat16" => tagged("TypeFP", tagged0("BFloat16")),
        "bool" => tagged0("TypeBool"),
        "str" => tagged0("TypeStr"),
        "char" => tagged0("TypeChar"),
        "unit" => tagged0("TypeUnit"),
        other => unreachable!("unexpected primitive type {other}"),
    }
}
