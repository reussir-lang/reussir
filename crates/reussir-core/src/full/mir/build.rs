//! Re-intern pass: rebuild the arena-allocated MIR from the owned [`raw`] AST
//! the grammar produces.
//!
//! The rebuilt MIR is **value-sound modulo arena re-interning**: every node's
//! type is read from the printed `: ty` annotation (never invented — there is no
//! placeholder), so the result equals the original up to (a) fresh type-arena
//! pointers, which interning makes value-equal anyway, and (b) a consistent
//! relabeling of the session-local symbol/`DefId` tables. The textual form is
//! keyed by stable `@symbol` strings, not those ids, so it stays portable across
//! sessions and (eventually) files. `print(parse(t)) == t` therefore witnesses
//! type soundness, since every type is in the text.

use lasso::Rodeo;
use reussir_syntax::kind::{InternKey, Resolver, TokenKey};
use reussir_syntax::source::FileId;
use rustc_hash::FxHashMap;

use crate::full::mir::{self, grammar as ir, raw};
use crate::ir_lex::lex;
use crate::ir_table::{
    Entries, NameId, PathId, PerEntry, Segments, TableBuilder, Tables, TokenId, TyId,
};
use crate::semi::const_eval::ConstValue;
use crate::semi::ctxt::{DefaultCap, TransformScript};
use crate::semi::hir::{ArithOp, CmpOp, IntRange, VarId};
use crate::semi::resolve::DefTable;
use crate::semi::ty::{DefId, Flexivity, FpTy, IntTy, Ty, TyCtxt, TyKind};
use crate::utils::string::StringToken;

/// A parsed program plus the fresh tables needed to re-print it.
pub struct Parsed<'tcx> {
    pub program: mir::Program<'tcx>,
    pub defs: DefTable<'static>,
    pub names: Names,
    /// The dump's source-file table, in id order: each file's display name.
    /// Function/expr spans are byte offsets into these files (by `FileId` =
    /// table index); a `<bracketed>` name is virtual (content not on disk).
    /// Empty for a dump printed without locations.
    pub files: Vec<String>,
}

/// A minimal [`Resolver`]: a fresh `TokenKey` interner for source names and
/// record-path segments encountered while parsing.
#[derive(Default)]
pub struct Names {
    strings: Vec<String>,
    map: FxHashMap<String, TokenKey>,
}

impl Names {
    fn intern(&mut self, s: &str) -> TokenKey {
        if let Some(&k) = self.map.get(s) {
            return k;
        }
        let key = TokenKey::try_from_u32(self.strings.len() as u32).expect("token-key space");
        self.strings.push(s.to_owned());
        self.map.insert(s.to_owned(), key);
        key
    }
}

impl Resolver<TokenKey> for Names {
    fn try_resolve(&self, key: TokenKey) -> Option<&str> {
        self.strings
            .get(key.into_u32() as usize)
            .map(String::as_str)
    }
}

/// Parse `text` into a fresh MIR program (interning into `tcx`).
pub fn parse_program<'tcx>(tcx: &TyCtxt<'tcx>, text: &str) -> Result<Parsed<'tcx>, String> {
    build_program(tcx, &parse_raw(text)?)
}

/// Parse `text` into its raw tree.
pub fn parse_raw(text: &str) -> Result<raw::Program, String> {
    let mut tables = TableBuilder::default();
    let (drop_order, items) = ir::ProgramParser::new()
        .parse(&mut tables, lex(text))
        .map_err(|e| format!("{e:?}"))?;
    let tables = tables.finish()?;
    Ok(raw::Program::from_items(drop_order, items, tables))
}

/// Build a fresh MIR program from its raw tree (interning into `tcx`).
pub fn build_program<'tcx>(tcx: &TyCtxt<'tcx>, raw: &raw::Program) -> Result<Parsed<'tcx>, String> {
    for r in &raw.records {
        if r.launch.is_some() && r.placement.is_none() {
            return Err("launch configuration requires a placement marker".into());
        }
        if r.placement.is_some()
            && (!matches!(r.default_cap, raw::DefCap::Value)
                || !matches!(&r.body, raw::RecordBody::Compound(_, fields) if fields.is_empty()))
        {
            return Err("a placement marker must be a non-generic, zero-field value struct".into());
        }
    }
    // The file table must be dense and in-order: spans index it positionally.
    let mut files = Vec::with_capacity(raw.files.len());
    for (i, f) in raw.files.iter().enumerate() {
        if f.id as usize != i {
            return Err(format!(
                "source-file table is not dense: entry {} declares id {}",
                i, f.id
            ));
        }
        files.push(f.name.clone());
    }
    for f in &raw.funcs {
        if let Some(id) = file_ref_check(&files, f.file) {
            return Err(id);
        }
    }
    for t in &raw.transforms {
        if let Some(id) = file_ref_check(&files, t.file) {
            return Err(id);
        }
    }
    for t in &raw.trampolines {
        if let Some(id) = file_ref_check(&files, t.file) {
            return Err(id);
        }
    }
    let string_literals = raw.tables.string_literals();
    let mut b = Builder {
        tcx,
        tables: &raw.tables,
        error: None,
        tys: Vec::with_capacity(raw.tables.tys.len()),
        syms: PerEntry::new(raw.tables.names.len()),
        keys: PerEntry::new(raw.tables.names.len()),
        records: PerEntry::new(raw.tables.paths.len()),
        symbols: Rodeo::default(),
        names: Names::default(),
        defs: DefTable::new(),
        ids: mir::ExprIdGen::default(),
        has_locations: !files.is_empty(),
    };
    for ty in &raw.tables.tys {
        let ty = b.table_ty(ty);
        b.tys.push(ty);
    }
    let program = b.program(raw, string_literals);
    if let Some(error) = b.error.take() {
        return Err(error);
    }
    Ok(Parsed {
        program,
        defs: b.defs,
        names: b.names,
        files,
    })
}

struct Builder<'a, 'tcx> {
    error: Option<String>,
    tcx: &'a TyCtxt<'tcx>,
    tables: &'a Tables<raw::Ty>,
    /// The types of the table, in its order.
    tys: Vec<Ty<'tcx>>,
    syms: PerEntry<NameId, mir::Symbol>,
    keys: PerEntry<NameId, TokenKey>,
    records: PerEntry<PathId, DefId>,
    symbols: Rodeo,
    names: Names,
    defs: DefTable<'static>,
    /// Fresh [`mir::ExprId`] anchors, regenerated deterministically on each
    /// parse. Ids are not part of the textual form, so a freshly re-interned
    /// tree re-numbers from zero without affecting round-trip text equality.
    ids: mir::ExprIdGen,
    /// Whether the dump has a source-file table.
    has_locations: bool,
}

impl<'a, 'tcx> Builder<'a, 'tcx> {
    /// The file of an item. An item without one belongs to the primary file in
    /// a dump without locations, and to a different package in all others.
    fn file_of(&self, file: Option<u32>) -> FileId {
        match file {
            Some(index) => FileId::from_index(index),
            None if self.has_locations => FileId::UNKNOWN,
            None => FileId::ROOT,
        }
    }

    /// Report invalid input. The first error is the result of the build.
    fn fail(&mut self, error: String) {
        self.error.get_or_insert(error);
    }

    fn text(&mut self, id: NameId) -> &'a str {
        self.tables.name(id).unwrap_or_else(|error| {
            self.fail(error);
            ""
        })
    }

    fn token(&mut self, id: TokenId) -> StringToken {
        self.tables.token(id).unwrap_or_else(|error| {
            self.fail(error);
            StringToken::from_text("")
        })
    }

    fn sym(&mut self, id: NameId) -> mir::Symbol {
        if let Some(symbol) = self.syms.get(id) {
            return symbol;
        }
        let text = self.text(id);
        let symbol = mir::Symbol(self.symbols.get_or_intern(text));
        self.syms.set(id, symbol);
        symbol
    }

    fn key(&mut self, id: NameId) -> TokenKey {
        if let Some(key) = self.keys.get(id) {
            return key;
        }
        let text = self.text(id);
        let key = self.names.intern(text);
        self.keys.set(id, key);
        key
    }

    /// A constant value; a record value names its record by path.
    fn const_value(&mut self, value: &raw::ConstValue) -> ConstValue<'tcx> {
        match value {
            raw::ConstValue::Scalar(scalar) => ConstValue::Scalar(scalar.clone()),
            raw::ConstValue::Seq { elem, elems } => ConstValue::Seq {
                elem: self.ty(*elem),
                elems: elems.iter().map(|e| self.const_value(e)).collect(),
            },
            raw::ConstValue::Record {
                path,
                variant,
                fields,
            } => ConstValue::Record {
                def: self.record_def(*path),
                variant: *variant,
                fields: fields.iter().map(|f| self.const_value(f)).collect(),
            },
        }
    }

    /// The `DefId` for a record path, declaring it on first sight.
    /// Multi-segment paths (`pkg::m::Cell`) split back into module + item
    /// name, so re-prints display the same qualified path.
    fn record_def(&mut self, path: PathId) -> DefId {
        if let Some(def) = self.records.get(path) {
            return def;
        }
        let mut segs = Segments::new();
        let result = self.tables.visit_segments(path, |segment| {
            segs.push(self.key(segment));
            Ok(())
        });
        if let Err(error) = result {
            self.fail(error);
            segs.push(self.names.intern(""));
        }
        let def = self.defs.lookup_record(&segs).unwrap_or_else(|| {
            let (name, module) = segs.split_last().expect("paths are never empty");
            self.defs.set_module(module.to_vec());
            self.defs.declare_record(*name).expect("fresh record decl")
        });
        self.records.set(path, def);
        def
    }

    /// Rebuild a record instance (symbol, nominal type, default capability, and
    /// ground layout) from its parsed declaration.
    fn record(&mut self, r: &raw::RecordDecl) -> mir::RecordInstance<'tcx> {
        let layout = match &r.body {
            raw::RecordBody::Compound(form, members) => {
                let ms: Vec<mir::Member<'tcx>> = members
                    .iter()
                    .map(|m| mir::Member {
                        ty: self.ty(m.ty),
                        is_field: m.is_field,
                        name: m.name.map(|n| self.sym(n)),
                    })
                    .collect();
                mir::RecordLayout::Compound(*form, self.tcx.alloc_slice(&ms))
            }
            raw::RecordBody::Variant(variants) => {
                let vs: Vec<mir::VariantDef<'tcx>> = variants
                    .iter()
                    .map(|v| {
                        let fields: Vec<Ty<'tcx>> = v.fields.iter().map(|&t| self.ty(t)).collect();
                        mir::VariantDef {
                            name: self.sym(v.name),
                            symbol: self.sym(v.symbol),
                            form: v.form.map_names(|names| {
                                let names = names.iter().map(|&n| self.sym(n)).collect::<Vec<_>>();
                                self.tcx.alloc_slice(&names)
                            }),
                            fields: self.tcx.intern_tys(&fields),
                        }
                    })
                    .collect();
                mir::RecordLayout::Variant(self.tcx.alloc_slice(&vs))
            }
            raw::RecordBody::Opaque {
                rust_name,
                drop_hook,
            } => mir::RecordLayout::Opaque {
                rust_name: mir::Symbol(self.symbols.get_or_intern(rust_name)),
                drop_hook: self.sym(*drop_hook),
            },
        };
        mir::RecordInstance {
            symbol: self.sym(r.symbol),
            ty: self.ty(r.ty),
            default_cap: def_cap(r.default_cap),
            repr_fixed: r.repr_fixed,
            launch: r.launch,
            placement: r
                .placement
                .as_ref()
                .map(|p| self.tcx.alloc(p.clone()).as_str()),
            layout,
        }
    }

    fn program(
        &mut self,
        raw: &raw::Program,
        string_literals: Vec<(StringToken, String)>,
    ) -> mir::Program<'tcx> {
        let records: Vec<mir::RecordInstance<'tcx>> =
            raw.records.iter().map(|r| self.record(r)).collect();
        let trampolines: Vec<mir::Trampoline> = raw
            .trampolines
            .iter()
            .map(|t| mir::Trampoline {
                export: self.sym(t.export),
                abi: self.text(t.abi).to_owned(),
                target: self.sym(t.target),
                import: t.import,
                span: t
                    .span
                    .map(|(start, end)| crate::surface::Span { start, end }),
                file: self.file_of(t.file),
            })
            .collect();
        let ffi_imports: Vec<mir::FfiImport> = raw
            .ffi_imports
            .iter()
            .map(|f| mir::FfiImport {
                release_bindings: f.release_bindings.iter().map(|&s| self.sym(s)).collect(),
                symbol: self.sym(f.symbol),
                boundary: self.sym(f.boundary),
                texture: f.texture.clone(),
            })
            .collect();
        let ffi_textures: Vec<mir::FfiTexture> = raw
            .ffi_textures
            .iter()
            .map(|t| mir::FfiTexture {
                release_bindings: t.release_bindings.iter().map(|&s| self.sym(s)).collect(),
                anchor: self.sym(t.anchor),
                texture: t.texture.clone(),
            })
            .collect();
        let ffi_rc_glue: Vec<mir::FfiRcGlue<'tcx>> = raw
            .ffi_rc_glue
            .iter()
            .map(|g| mir::FfiRcGlue {
                ty: self.ty(g.ty),
                acquire: self.sym(g.acquire),
                release: self.sym(g.release),
            })
            .collect();
        let ffi_trait_glue: Vec<mir::FfiTraitGlue<'tcx>> = raw
            .ffi_trait_glue
            .iter()
            .map(|g| mir::FfiTraitGlue {
                ty: self.ty(g.ty),
                ret: self.ty(g.ret),
                entry: self.sym(g.entry),
                target: self.sym(g.target),
            })
            .collect();
        let functions: Vec<mir::Function<'tcx>> = raw.funcs.iter().map(|f| self.func(f)).collect();
        let transform_scripts = raw
            .transforms
            .iter()
            .map(|script| TransformScript {
                body: script.body.clone(),
                span: script
                    .span
                    .map(|(start, end)| crate::surface::Span { start, end }),
                file: self.file_of(script.file),
            })
            .collect();

        // Move the freshly-built symbol interner into the program.
        let symbols = std::mem::take(&mut self.symbols);
        mir::Program {
            drop_order: raw.drop_order,
            functions,
            records,
            trampolines,
            string_literals,
            transform_scripts,
            ffi_imports,
            ffi_textures,
            ffi_rc_glue,
            ffi_trait_glue,
            symbols,
        }
    }

    fn func(&mut self, f: &raw::Func) -> mir::Function<'tcx> {
        let symbol = self.sym(f.symbol);
        let params = f
            .params
            .iter()
            .map(|p| mir::Param {
                name: self.key(p.name),
                var: VarId(p.var),
                ty: self.ty(p.ty),
            })
            .collect();
        let return_ty = self.ty(f.ret);
        let body = f.body.as_ref().map(|b| self.expr_ref(b));
        mir::Function {
            symbol,
            transform_anchor: f.transform_anchor,
            inline: f.inline,
            cold: f.cold,
            visibility: if f.is_pub {
                crate::surface::Visibility::Public
            } else {
                crate::surface::Visibility::Private
            },
            mono_exported: f.mono_exported,
            is_regional: f.regional,
            is_kernel: f.kernel,
            params,
            return_ty,
            body,
            file: self.file_of(f.file),
            span: f
                .span
                .map(|(start, end)| crate::surface::Span { start, end }),
        }
    }

    fn ty(&mut self, id: TyId) -> Ty<'tcx> {
        match self.tys.get(id.index()) {
            Some(&ty) => ty,
            None => {
                self.fail(format!(
                    "type {} is not in the table before its use",
                    id.index()
                ));
                self.tcx.mk_unit()
            }
        }
    }

    /// Build one entry of the type table.
    fn table_ty(&mut self, t: &raw::Ty) -> Ty<'tcx> {
        match t {
            raw::Ty::Signed(w) => self.tcx.mk_int(IntTy::Signed(*w)),
            raw::Ty::Unsigned(w) => self.tcx.mk_int(IntTy::Unsigned(*w)),
            raw::Ty::Ieee(w) => self.tcx.mk_fp(FpTy::Ieee(*w)),
            raw::Ty::BFloat16 => self.tcx.mk_fp(FpTy::BFloat16),
            raw::Ty::Bool => self.tcx.mk_bool(),
            raw::Ty::Str => self.tcx.mk_str(),
            raw::Ty::Char => self.tcx.mk_char(),
            raw::Ty::Unit => self.tcx.mk_unit(),
            raw::Ty::Tuple(fields) => {
                let fields: Vec<_> = fields.iter().map(|&f| self.ty(f)).collect();
                self.tcx.mk_tuple(&fields)
            }
            raw::Ty::Bottom => self.tcx.mk(TyKind::Bottom),
            raw::Ty::Nullable(inner) => {
                let inner = self.ty(*inner);
                self.tcx.mk_nullable(inner)
            }
            raw::Ty::ConstSeq(elem) => {
                let elem = self.ty(*elem);
                self.tcx.mk_const_seq(elem)
            }
            raw::Ty::BigInt(b) => self.tcx.mk(TyKind::BigInt(*b)),
            raw::Ty::Cell { inner, kind } => {
                let inner = self.ty(*inner);
                self.tcx.mk_cell(inner, *kind)
            }
            raw::Ty::Arc(inner) => {
                let inner = self.ty(*inner);
                self.tcx.mk_arc(inner)
            }
            raw::Ty::Record { cap: c, path, args } => {
                let def = self.record_def(*path);
                let args: Vec<Ty<'tcx>> = args.iter().map(|&a| self.ty(a)).collect();
                self.tcx.mk_record(def, &args, cap(*c))
            }
            raw::Ty::Closure { params, ret } => {
                let params: Vec<Ty<'tcx>> = params.iter().map(|&p| self.ty(p)).collect();
                let ret = self.ty(*ret);
                self.tcx.mk_closure(&params, ret)
            }
            raw::Ty::Array { elem, dims } => {
                let elem = self.ty(*elem);
                self.tcx.mk_array(elem, dims)
            }
            raw::Ty::DefaultPlacement => self.tcx.mk(TyKind::DefaultPlacement),
            raw::Ty::GenericAddrSpace => self.tcx.mk(TyKind::GenericAddrSpace),
            raw::Ty::Simd {
                elem,
                dims,
                scalable,
            } => {
                let elem = self.ty(*elem);
                self.tcx.mk_simd(elem, dims, *scalable)
            }
            raw::Ty::Ptr { space, kind } => {
                let space = self.ty(*space);
                self.tcx.mk_ptr(space, *kind)
            }
            raw::Ty::DevArray {
                elem,
                dims,
                placement,
            } => {
                let elem = self.ty(*elem);
                let placement = placement.map(|p| self.ty(p));
                self.tcx.mk_devarray(elem, dims, placement)
            }
            raw::Ty::Token => self.tcx.mk(TyKind::Token),
            raw::Ty::Future(payloads) => {
                let payloads: Vec<_> = payloads.iter().map(|&p| self.ty(p)).collect();
                self.tcx.mk_future(&payloads)
            }
            raw::Ty::Tensor { elem, dims } => {
                let elem = self.ty(*elem);
                self.tcx.mk_tensor(elem, dims)
            }
        }
    }

    fn expr_ref(&mut self, e: &raw::Expr) -> &'tcx mir::Expr<'tcx> {
        let lowered = self.expr(e);
        self.tcx.alloc(lowered)
    }

    fn expr_slice(&mut self, es: &[raw::Expr]) -> &'tcx [mir::Expr<'tcx>] {
        let v: Vec<mir::Expr<'tcx>> = es.iter().map(|e| self.expr(e)).collect();
        self.tcx.alloc_slice(&v)
    }

    // ----- decision trees -----

    fn tree_ref(&mut self, t: &raw::Tree) -> &'tcx mir::DecisionTree<'tcx> {
        let lowered = self.tree(t);
        self.tcx.alloc(lowered)
    }

    fn tree(&mut self, t: &raw::Tree) -> mir::DecisionTree<'tcx> {
        use mir::DecisionTree as D;
        match t {
            raw::Tree::Uncovered => D::Uncovered,
            raw::Tree::Unreachable => D::Unreachable,
            raw::Tree::Leaf { bindings, body } => D::Leaf {
                body: self.expr_ref(body),
                bindings: self.bindings(bindings),
            },
            raw::Tree::Guard {
                bindings,
                guard,
                success,
                failure,
            } => D::Guard {
                bindings: self.bindings(bindings),
                guard: self.expr_ref(guard),
                success: self.tree_ref(success),
                failure: self.tree_ref(failure),
            },
            raw::Tree::Switch { scrutinee, cases } => D::Switch {
                scrutinee: self.tcx.alloc_slice(scrutinee),
                cases: self.cases(cases),
            },
        }
    }

    fn bindings(&mut self, bs: &[raw::Binding]) -> &'tcx [mir::Binding<'tcx>] {
        let v: Vec<mir::Binding<'tcx>> = bs
            .iter()
            .map(|(var, path)| (VarId(*var), self.tcx.alloc_slice(path)))
            .collect();
        self.tcx.alloc_slice(&v)
    }

    fn cases(&mut self, c: &raw::Cases) -> mir::SwitchCases<'tcx> {
        use mir::SwitchCases as S;
        match c {
            raw::Cases::Int {
                cases,
                ranges,
                default,
            } => {
                let mut cs = Vec::with_capacity(cases.len());
                for raw::IntCase { value, tree } in cases {
                    cs.push((self.tcx.alloc(value.clone()), self.tree(tree)));
                }
                let mut rs = Vec::with_capacity(ranges.len());
                for (r, t) in ranges {
                    let range = match r {
                        raw::Range::AtLeast(n) => IntRange::AtLeast(self.tcx.alloc(n.clone())),
                        raw::Range::AtMost(n) => IntRange::AtMost(self.tcx.alloc(n.clone())),
                    };
                    rs.push((range, self.tree(t)));
                }
                let default = self.tree_ref(default);
                S::Int {
                    cases: self.tcx.alloc_slice(&cs),
                    ranges: self.tcx.alloc_slice(&rs),
                    default,
                }
            }
            raw::Cases::Bool { if_true, if_false } => S::Bool {
                if_true: self.tree_ref(if_true),
                if_false: self.tree_ref(if_false),
            },
            raw::Cases::Char { cases, default } => {
                let mut cs = Vec::with_capacity(cases.len());
                for (c, t) in cases {
                    cs.push((*c, self.tree(t)));
                }
                S::Char {
                    cases: self.tcx.alloc_slice(&cs),
                    default: self.tree_ref(default),
                }
            }
            raw::Cases::Ctor(arms) => {
                let mut v = Vec::with_capacity(arms.len());
                for t in arms {
                    v.push(self.tree(t));
                }
                S::Ctor(self.tcx.alloc_slice(&v))
            }
            raw::Cases::Str { cases, default } => {
                let mut cs = Vec::with_capacity(cases.len());
                for (token, t) in cases {
                    cs.push((self.token(*token), self.tree(t)));
                }
                let default = self.tree_ref(default);
                S::String {
                    cases: self.tcx.alloc_slice(&cs),
                    default,
                }
            }
            raw::Cases::Nullable { non_null, null } => S::Nullable {
                non_null: self.tree_ref(non_null),
                null: self.tree_ref(null),
            },
        }
    }

    /// Lower a typed raw node. The type is **always** read from `e.ty` (printed
    /// by the serializer for every node) — never invented — so the result is
    /// value-sound modulo type re-interning.
    fn expr(&mut self, e: &raw::Expr) -> mir::Expr<'tcx> {
        use mir::ExprKind as M;
        let ty = self.ty(e.ty);
        let kind: M<'tcx> = match &*e.kind {
            raw::Kind::ConstInt(n) => M::ConstInt(self.tcx.alloc(n.clone())),
            raw::Kind::ConstFloat(f) => M::ConstFloat(self.tcx.alloc(f.clone())),
            raw::Kind::ConstBool(b) => M::ConstBool(*b),
            raw::Kind::ConstChar(c) => M::ConstChar(*c),
            raw::Kind::GlobalStr(token) => M::GlobalStr(self.token(*token)),
            raw::Kind::ConstSeq(elems) => {
                let elems: Vec<_> = elems.iter().map(|e| self.const_value(e)).collect();
                M::ConstSeq(self.tcx.alloc(elems).as_slice())
            }
            raw::Kind::Var(v) => M::Var(VarId(*v)),
            raw::Kind::Poison => M::Poison,
            raw::Kind::Negate(x) => M::Negate(self.expr_ref(x)),
            raw::Kind::Not(x) => M::Not(self.expr_ref(x)),
            raw::Kind::Arith(l, op, r) => M::Arith(self.expr_ref(l), arith(*op), self.expr_ref(r)),
            raw::Kind::Cmp(l, op, r) => M::Cmp(self.expr_ref(l), cmp(*op), self.expr_ref(r)),
            raw::Kind::Cast(x, t) => {
                let t = self.ty(*t);
                M::Cast(self.expr_ref(x), t)
            }
            raw::Kind::TypeOffset(t) => M::TypeOffset(self.ty(*t)),
            raw::Kind::If(c, t, f) => M::If(self.expr_ref(c), self.expr_ref(t), self.expr_ref(f)),
            raw::Kind::RegionRun(x) => M::RegionRun(self.expr_ref(x)),
            raw::Kind::Async { captures, body } => {
                let captures: Vec<_> = captures
                    .iter()
                    .map(|&(v, t)| (VarId(v), self.ty(t)))
                    .collect();
                M::Async(mir::ClosureExpr {
                    captures: self.tcx.alloc_slice(&captures),
                    params: &[],
                    body: self.expr_ref(body),
                })
            }
            raw::Kind::Proj(base, path) => {
                let base = self.expr_ref(base);
                M::Proj(base, self.tcx.alloc_slice(path))
            }
            raw::Kind::Assign(dst, field, src) => {
                M::Assign(self.expr_ref(dst), *field, self.expr_ref(src))
            }
            raw::Kind::Let { var, name, value } => {
                let name = self.key(*name);
                M::Let {
                    var: VarId(*var),
                    name,
                    value: self.expr_ref(value),
                }
            }
            raw::Kind::Seq(items) => M::Seq(self.expr_slice(items)),
            raw::Kind::While {
                state,
                initial,
                condition,
                body,
            } => {
                let initial = self.expr_ref(initial);
                let condition = self.expr_ref(condition);
                let body = self.expr_ref(body);
                if initial.ty != ty
                    || body.ty != ty
                    || !(matches!(condition.ty.kind(), TyKind::Bool)
                        || matches!(condition.ty.kind(), TyKind::Tensor { elem, dims } if dims.is_empty() && matches!(elem.kind(), TyKind::Bool)))
                {
                    self.fail("while state/body types must agree and condition must be bool or rank-zero Tensor<bool>".into());
                }
                M::While {
                    state: VarId(*state),
                    initial,
                    condition,
                    body,
                }
            }
            raw::Kind::Tuple(items) => {
                let fields = self.expr_slice(items);
                if !matches!(ty.kind(), TyKind::Tuple(types) if types.len() == fields.len() && types.iter().zip(fields.iter()).all(|(&t, f)| t == f.ty))
                {
                    self.fail(
                        "tuple expression fields do not match its annotated tuple type".into(),
                    );
                }
                M::Tuple(fields)
            }
            raw::Kind::Launch { symbol, args } => {
                let callee = self.sym(*symbol);
                M::Launch {
                    callee,
                    args: self.expr_slice(args),
                }
            }
            raw::Kind::Call {
                regional,
                symbol,
                args,
            } => {
                let callee = self.sym(*symbol);
                M::Call {
                    callee,
                    args: self.expr_slice(args),
                    regional: *regional,
                }
            }
            raw::Kind::Ctor { symbol, args } => {
                let record = self.sym(*symbol);
                M::Ctor {
                    record,
                    args: self.expr_slice(args),
                }
            }
            raw::Kind::Variant {
                symbol,
                variant,
                args,
            } => {
                let record = self.sym(*symbol);
                M::Variant {
                    record,
                    variant: *variant,
                    args: self.expr_slice(args),
                }
            }
            raw::Kind::Intrinsic {
                family,
                name,
                imm,
                args,
            } => {
                let (family, name) = (self.text(*family), self.text(*name));
                let op =
                    crate::intrinsic::IntrinsicOp::parse(family, name, *imm).unwrap_or_else(|| {
                        self.fail(format!(
                            "unknown intrinsic {family}::{name} or invalid immediate"
                        ));
                        crate::intrinsic::IntrinsicOp::Panic
                    });
                let args = self.expr_slice(args);
                if let crate::intrinsic::IntrinsicOp::Pjrt { func } = op {
                    if let Err(error) = crate::intrinsic::validate_pjrt(
                        func,
                        ty,
                        &args.iter().map(|e| e.ty).collect::<Vec<_>>(),
                    ) {
                        self.fail(error);
                    }
                }
                M::Intrinsic { op, args }
            }
            raw::Kind::ArrayOp { op, args } => {
                let name = self.text(*op);
                let args = self.expr_slice(args);
                match crate::intrinsic::ArrayFn::parse(name) {
                    Some(op) => M::ArrayOp { op, args },
                    None => {
                        self.fail(format!("unknown array operation {name}"));
                        M::Poison
                    }
                }
            }
            raw::Kind::TensorOp { op, args } => {
                let name = self.text(*op);
                let args = self.expr_slice(args);
                match crate::intrinsic::TensorFn::parse(name) {
                    Some(op) => M::TensorOp { op, args },
                    None => {
                        self.fail(format!("unknown tensor operation {name}"));
                        M::Poison
                    }
                }
            }
            raw::Kind::NullableCall(inner) => {
                M::NullableCall(inner.as_ref().map(|x| self.expr_ref(x)))
            }
            raw::Kind::ClosureCall { target, args } => {
                let target = self.expr_ref(target);
                M::ClosureCall {
                    target,
                    args: self.expr_slice(args),
                }
            }
            raw::Kind::Closure {
                captures,
                params,
                body,
            } => {
                let caps: Vec<(VarId, Ty<'tcx>)> = captures
                    .iter()
                    .map(|&(v, t)| (VarId(v), self.ty(t)))
                    .collect();
                let captures = self.tcx.alloc_slice(&caps);
                let ps: Vec<(VarId, Ty<'tcx>)> = params
                    .iter()
                    .map(|&(v, t)| (VarId(v), self.ty(t)))
                    .collect();
                let mir_params = self.tcx.alloc_slice(&ps);
                let body = self.expr_ref(body);
                M::Closure(mir::ClosureExpr {
                    captures,
                    params: mir_params,
                    body,
                })
            }
            raw::Kind::Match(scrut, tree) => {
                let scrut = self.expr_ref(scrut);
                M::Match(scrut, self.tree(tree))
            }
        };
        if let M::Async(c) = &kind {
            if let Err(error) = crate::async_check::mir(&c.captures, &c.body, ty) {
                self.fail(error);
            }
        }
        if let M::TensorOp { op, args } = &kind {
            if let Err(error) = crate::async_check::mir_tensor_op(*op, ty, args) {
                self.fail(error);
            }
        }
        mir::Expr {
            id: self.ids.fresh(),
            kind,
            ty,
            span: e
                .span
                .map(|(start, end)| crate::surface::Span { start, end }),
        }
    }
}

fn cap(c: raw::Cap) -> Flexivity {
    match c {
        raw::Cap::None => Flexivity::Irrelevant,
        raw::Cap::Flex => Flexivity::Flex,
        raw::Cap::Rigid => Flexivity::Rigid,
        raw::Cap::Regional => Flexivity::Regional,
    }
}

fn def_cap(c: raw::DefCap) -> DefaultCap {
    match c {
        raw::DefCap::Value => DefaultCap::Value,
        raw::DefCap::Shared => DefaultCap::Shared,
        raw::DefCap::Regional => DefaultCap::Regional,
    }
}

fn arith(op: raw::ArithOp) -> ArithOp {
    match op {
        raw::ArithOp::Add => ArithOp::Add,
        raw::ArithOp::Sub => ArithOp::Sub,
        raw::ArithOp::Mul => ArithOp::Mul,
        raw::ArithOp::Div => ArithOp::Div,
        raw::ArithOp::Mod => ArithOp::Mod,
        raw::ArithOp::And => ArithOp::And,
        raw::ArithOp::Or => ArithOp::Or,
        raw::ArithOp::BitAnd => ArithOp::BitAnd,
        raw::ArithOp::BitOr => ArithOp::BitOr,
        raw::ArithOp::BitXor => ArithOp::BitXor,
        raw::ArithOp::Shl => ArithOp::Shl,
        raw::ArithOp::Shr => ArithOp::Shr,
    }
}

fn cmp(op: raw::CmpOp) -> CmpOp {
    match op {
        raw::CmpOp::Lt => CmpOp::Lt,
        raw::CmpOp::Gt => CmpOp::Gt,
        raw::CmpOp::Le => CmpOp::Le,
        raw::CmpOp::Ge => CmpOp::Ge,
        raw::CmpOp::Eq => CmpOp::Eq,
        raw::CmpOp::Ne => CmpOp::Ne,
    }
}

/// Reject an `in <id>` reference past the end of the dump's file table.
fn file_ref_check(files: &[String], file: Option<u32>) -> Option<String> {
    match file {
        Some(id) if id as usize >= files.len() => Some(format!(
            "item references file {id}, but the source-file table has {} entr(y/ies)",
            files.len()
        )),
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use super::{build_program, parse_program, parse_raw};
    use crate::full::mir::print::Printer;
    use crate::full::mir::raw;
    use crate::full::mono::monomorphize;
    use crate::ir_table::Tables;
    use crate::semi::elaborate;
    use crate::utils::string::StringToken;
    use crate::{surface, with_tcx};

    #[test]
    fn device_transfers_roundtrip_and_reject_malformed_signatures() {
        roundtrip(
            r#"
            import core::intrinsic::pjrt;
            pub fn copy(x:[u32;?,3])->[u32;?,3] { pjrt::download(pjrt::upload(x)) }
            pub fn alloc(n:u64)->DevArray<[i32;?,3]> { pjrt::alloc<DevArray<[i32;?,3]>>(n, 7) }
        "#,
        );
        with_tcx(|tcx| {
            for body in [
                "intrinsic#pjrt#upload#0(v0 : u64) : DevArray<i32>",
                "intrinsic#pjrt#alloc#0(v0 : u64) : DevArray<[i32;?,3]>",
                "intrinsic#pjrt#unknown#0(v0 : u64) : DevArray<i32>",
                "intrinsic#pjrt#upload#1(v0 : u64) : DevArray<u64>",
            ] {
                let text = format!("pub fn #bad(v0 (x): u64) -> DevArray<i32> {{ {body} }}");
                assert!(parse_program(tcx, &text).is_err(), "accepted {body}");
            }
        });
    }

    #[test]
    fn qualified_nominal_builtin_names_roundtrip() {
        for name in [
            "Future",
            "Token",
            "Tensor",
            "DevArray",
            "DefaultPlacement",
            "Ptr",
            "ConstPtr",
            "GenericAddrSpace",
            "Arc",
            "Nullable",
            "Cell",
            "RefCell",
            "Atomic",
            "Mutex",
            "FlatLock",
            "RwLock",
            "ConstSeq",
            "Nat",
            "Int",
            // Not builtin names, but the lexer has tokens for them.
            "v1",
            "v01",
            "v99999999999",
            "i1",
            "u08",
            "i99999",
            "f16",
            "bf16",
        ] {
            for path in [
                format!("app::{name}"),
                format!("{name}::S"),
                name.to_string(),
            ] {
                with_tcx(|tcx| {
                    let input = format!(
                        "record @rec : value struct #{path} {{ \"n\": i32 }}; fn @identity(v0 (x): #{path}) -> #{path} {{ v0 : #{path} }}"
                    );
                    let parsed = parse_program(tcx, &input).expect("nominal builtin name");
                    let printed =
                        Printer::new(&parsed.defs, &parsed.names).program(&parsed.program);
                    assert!(printed.contains(&format!("#{path}")), "{printed}");
                    let reparsed = parse_program(tcx, &printed).expect("reparse nominal name");
                    assert_eq!(
                        printed,
                        Printer::new(&reparsed.defs, &reparsed.names).program(&reparsed.program)
                    );
                });
            }
        }
    }

    #[test]
    fn async_captures_roundtrip() {
        roundtrip(
            r#"
            import core::intrinsic::tensor;
            #[kernel] fn helper<T>(x: Tensor<[T; 8]>, i:i64) -> Future<Tensor<[T;2]>> {
                async { let slice=tensor::dynamic_slice<Tensor<[T;2]>>(x,(i,)); slice }
            }
            #[kernel] pub fn forward(x:Tensor<[f32;8]>,i:i64)->Tensor<[f32;2]> {
                tensor::async_done(helper(x,i))
            }
"#,
        );
    }

    /// Print a program, parse it back, re-print, and assert text equality
    /// (the text-faithful round-trip contract).
    fn roundtrip(source: &str) {
        with_tcx(|tcx| {
            let interner = std::sync::Arc::new(reussir_syntax::new_threaded_interner());
            let parse = reussir_syntax::parse_with_interner(source, interner.clone());
            assert!(parse.ok(), "parse errors: {:#?}", parse.errors);
            let prog = surface::program(&parse.root);
            let elab = elaborate(tcx, &prog, &interner);
            assert!(!elab.has_errors(), "elab errors: {:#?}", elab.reports);
            let (full, reports) = monomorphize(&elab.mono_input());
            assert!(reports.is_empty(), "mono reports: {reports:#?}");

            let text = Printer::new(&elab.defs, elab.resolver).program(&full);
            let parsed = parse_program(tcx, &text).expect("re-parse");
            assert_eq!(
                parsed
                    .program
                    .functions
                    .iter()
                    .filter(|function| function.transform_anchor)
                    .count(),
                full.functions
                    .iter()
                    .filter(|function| function.transform_anchor)
                    .count()
            );
            let exported = |p: &crate::full::mir::Program<'_>| {
                let marks = p.functions.iter().map(|f| f.mono_exported);
                marks.collect::<Vec<_>>()
            };
            assert_eq!(exported(&parsed.program), exported(&full));
            assert_eq!(
                parsed
                    .program
                    .transform_scripts
                    .iter()
                    .map(|script| &script.body)
                    .collect::<Vec<_>>(),
                full.transform_scripts
                    .iter()
                    .map(|script| &script.body)
                    .collect::<Vec<_>>()
            );
            let text2 = Printer::new(&parsed.defs, &parsed.names).program(&parsed.program);
            assert_eq!(
                text, text2,
                "round-trip mismatch\n=== printed ===\n{text}\n=== reparsed ===\n{text2}"
            );
        });
    }

    /// The lossless form: print WITH the source cache (file table, per-fn
    /// `in <file>`, node spans), parse back, re-print against a cache rebuilt
    /// from the dump's own table, and assert text equality.
    fn roundtrip_with_locations(source: &str) {
        use reussir_syntax::source::SourceCache;
        with_tcx(|tcx| {
            let interner = std::sync::Arc::new(reussir_syntax::new_threaded_interner());
            let parse = reussir_syntax::parse_with_interner(source, interner.clone());
            assert!(parse.ok(), "parse errors: {:#?}", parse.errors);
            let prog = surface::program(&parse.root);
            let elab = elaborate(tcx, &prog, &interner);
            assert!(!elab.has_errors(), "elab errors: {:#?}", elab.reports);
            let (full, reports) = monomorphize(&elab.mono_input());
            assert!(reports.is_empty(), "mono reports: {reports:#?}");

            let cache = SourceCache::single("<test>", source);
            let text = Printer::with_sources(&elab.defs, elab.resolver, &cache).program(&full);
            assert!(
                text.contains("0 = \"<test>\";"),
                "file table missing:\n{text}"
            );
            assert!(text.contains(" in 0"), "fn file reference missing:\n{text}");
            let parsed = parse_program(tcx, &text).expect("re-parse");
            assert_eq!(parsed.files, vec!["<test>".to_string()]);
            assert_eq!(
                parsed
                    .program
                    .transform_scripts
                    .iter()
                    .map(|script| (&script.body, script.file, script.span))
                    .collect::<Vec<_>>(),
                full.transform_scripts
                    .iter()
                    .map(|script| (&script.body, script.file, script.span))
                    .collect::<Vec<_>>()
            );
            let tramp_locs = |p: &crate::full::mir::Program<'_>| {
                p.trampolines
                    .iter()
                    .map(|t| (p.symbol(t.export).to_owned(), t.file, t.span))
                    .collect::<Vec<_>>()
            };
            assert_eq!(tramp_locs(&parsed.program), tramp_locs(&full));
            let fn_locs = |p: &crate::full::mir::Program<'_>| {
                p.functions
                    .iter()
                    .map(|f| (p.symbol(f.symbol).to_owned(), f.file, f.span))
                    .collect::<Vec<_>>()
            };
            assert_eq!(fn_locs(&parsed.program), fn_locs(&full));
            assert!(
                full.functions.iter().any(|f| f.span.is_some()),
                "fn declaration span missing:\n{text}"
            );
            let mut cache2 = SourceCache::new();
            for name in &parsed.files {
                cache2.add_unavailable(name);
            }
            let text2 = Printer::with_sources(&parsed.defs, &parsed.names, &cache2)
                .program(&parsed.program);
            assert_eq!(
                text, text2,
                "lossless round-trip mismatch\n=== printed ===\n{text}\n=== reparsed ===\n{text2}"
            );
        });
    }

    #[test]
    fn rejects_malformed_tuple_annotations() {
        for (value, ty) in [
            ("(1 : i32, true : bool)", "(i32,)"),
            ("(1 : i32, true : bool)", "(bool, i32)"),
            ("(1 : i32,)", "i32"),
        ] {
            with_tcx(|tcx| {
                let input = format!("fn @bad() -> {ty} {{ {value} : {ty} }}");
                let error = match parse_program(tcx, &input) {
                    Ok(_) => panic!("accepted {input}"),
                    Err(error) => error,
                };
                assert!(error.contains("tuple expression fields"), "{error}");
            });
        }
    }

    #[test]
    fn roundtrips_constructor_forms_and_named_variants() {
        let source = r#"
            pub struct [value] Unit;
            pub struct [value] Empty();
            pub struct [value] Named {}
            pub enum [value] Item<T> { Missing, Empty(), Blank {}, Pair(T, T), Entry { key: T, value: T } }
            pub fn make(k: i32) -> (Unit, Empty, Named, Item<i32>) {
                (Unit, Empty(), Named {}, Item::Entry { value: 1, key: k })
            }
            pub fn read(item: Item<i32>) -> i32 {
                match item {
                    Item::Entry { value, .. } => value,
                    Item::Pair(.., last) => last,
                    _ => 0,
                }
            }
        "#;
        roundtrip(source);
        roundtrip_with_locations(source);
    }

    #[test]
    fn roundtrips_structural_tuples_and_destructuring() {
        roundtrip(
            r#"
            pub fn id<T>(x: T) -> T { x }
            pub fn pair(x: i32) -> ((), (i32, bool), ()) { ((), (id(x), true), ()) }
            pub fn singleton(x: i32) -> (i32,) { (x,) }
            pub fn use_pair(x: i32) -> i32 {
                let ((), (n, b), ()): ((), (i32, bool), ()) = pair(x);
                match (b, n) { (true, value) => value, (false, _) => 0 }
            }
            pub fn call_tuple(f: ((i32, bool),) -> i32, p: (i32, bool)) -> i32 { f(p) }
        "#,
        );
    }

    #[test]
    fn roundtrips_integer_range_arms() {
        with_tcx(|tcx| {
            let input = "fn @sign(v0 (i): Int) -> Nat { match v0 : Int { switch scrut { \
             0 => { => 0 : Nat } \
             1.. => { v1=scrut.0.0 => v1 : Nat } \
             ..-1 => { v2=scrut.0 => v2 : Nat } \
             _ => { unreachable } } } : Nat }";
            let p = parse_program(tcx, input).expect("parse range arms");
            let printed = Printer::new(&p.defs, &p.names).program(&p.program);
            for arm in ["0 => {", "1.. => {", "..-1 => {", "_ => {"] {
                assert!(printed.contains(arm), "{printed}");
            }
            assert!(printed.find("1..") < printed.find("..-1"), "{printed}");
        });
    }

    #[test]
    fn roundtrips_bigint_types() {
        with_tcx(|tcx| {
            let input = "fn @widen(v0 (n): Nat) -> Int { 5 : Int }";
            let p = parse_program(tcx, input).expect("parse built-in integer types");
            let printed = Printer::new(&p.defs, &p.names).program(&p.program);
            assert!(printed.contains("(n): Nat) -> Int {"), "{printed}");
            assert!(printed.contains("5 : Int"), "{printed}");
        });
    }

    #[test]
    fn roundtrips_const_seq_literals() {
        for (ty, value) in [
            ("ConstSeq<u64>", "ConstSeq[0, 18446744073709551615]"),
            ("ConstSeq<bool>", "ConstSeq[true, false]"),
            (
                "ConstSeq<ConstSeq<u8>>",
                "ConstSeq[ConstSeq[] : ConstSeq<u8>, ConstSeq[7] : ConstSeq<u8>]",
            ),
        ] {
            with_tcx(|tcx| {
                let input = format!("fn @seq() -> {ty} {{ {value} : {ty} }}");
                let p = parse_program(tcx, &input).expect("parse const_seq literal");
                let printed = Printer::new(&p.defs, &p.names).program(&p.program);
                assert!(printed.contains(&format!("{value} : {ty}")), "{printed}");
            });
        }
    }

    #[test]
    fn roundtrips_tensor_and_async_types() {
        for ty in [
            "Token",
            "Future<Tensor<f32>>",
            "Future<Tensor<[u32; ?, 0]>, Tensor<bool>>",
            "Tensor<f32>",
            "Tensor<bool>",
            "Tensor<[i32; 2, 3]>",
            "Tensor<[bf16; ?, 0]>",
            "Tensor<[u64; 9223372036854775807]>",
        ] {
            with_tcx(|tcx| {
                let input = format!("fn @identity(v0 (x): {ty}) -> {ty} {{ v0 : {ty} }}");
                let p = parse_program(tcx, &input).expect("parse tensor type");
                let printed = Printer::new(&p.defs, &p.names).program(&p.program);
                assert!(printed.contains(ty), "{printed}");
                let p = parse_program(tcx, &printed).expect("reparse tensor type");
                let reprinted = Printer::new(&p.defs, &p.names).program(&p.program);
                assert_eq!(printed, reprinted);
            });
        }
    }

    #[test]
    fn rejects_out_of_range_tensor_dimensions_without_panicking() {
        for dimension in [
            "-1",
            "9223372036854775808",
            "18446744073709551615",
            "18446744073709551616",
        ] {
            with_tcx(|tcx| {
                let text =
                    format!("fn @bad(v0 (x): Tensor<[f32; {dimension}]>) -> () {{ () : () }}");
                assert!(
                    parse_program(tcx, &text).is_err(),
                    "accepted dimension {dimension}"
                );
            });
        }
    }

    #[test]
    fn roundtrips_tensor_annotations_and_generic_elements() {
        roundtrip(
            "import core::intrinsic::tensor; pub fn inspect<T>(x: [T; 4]) -> u64 { let t: Tensor<[T; 4]> = tensor::of(x); tensor::dim(t, 0) } pub fn use_it(x: [i32; 4]) -> u64 { inspect(x) }",
        );
    }

    #[test]
    fn source_file_table_escapes_debug_quoted_names() {
        use reussir_syntax::source::SourceCache;
        let source = "fn id(x: i32) -> i32 { x }";
        let file_name = r#"<quoted"path\name>"#;

        with_tcx(|tcx| {
            let interner = std::sync::Arc::new(reussir_syntax::new_threaded_interner());
            let parse = reussir_syntax::parse_with_interner(source, interner.clone());
            assert!(parse.ok(), "parse errors: {:#?}", parse.errors);
            let prog = surface::program(&parse.root);
            let elab = elaborate(tcx, &prog, &interner);
            assert!(!elab.has_errors(), "elab errors: {:#?}", elab.reports);
            let (full, reports) = monomorphize(&elab.mono_input());
            assert!(reports.is_empty(), "mono reports: {reports:#?}");

            let mut cache = SourceCache::new();
            cache.add_virtual(file_name, source);
            let text = Printer::with_sources(&elab.defs, elab.resolver, &cache).program(&full);
            assert!(
                text.contains(r#"0 = "<quoted\"path\\name>";"#),
                "file table was not debug-escaped:\n{text}"
            );
            let parsed = parse_program(tcx, &text).expect("re-parse");
            assert_eq!(parsed.files, vec![file_name.to_string()]);
        });
    }

    #[test]
    fn locations_survive_the_textual_round_trip() {
        roundtrip_with_locations(
            "pub fn fib(n: u64) -> u64 { \
             let m = n + 1; \
             if n <= 1 { m } else { fib(n - 1) + fib(n - 2) } }\n\
             extern \"C\" trampoline \"fib_ffi\" = fib;",
        );
    }

    #[test]
    fn roundtrips_launch_configuration_and_buffer_products() {
        roundtrip(
            r#"
            #[placement(devices = "0")]
            #[launch(backend_optimization_level = "2", donation = "none")]
            pub struct [value] Config {}
            #[kernel] fn helper<T>(x: Tensor<T>) -> Tensor<T> { x }
            #[kernel] fn nested<T>(x: (Tensor<T>, ((), bool))) -> Tensor<T> {
                if x.1.1 { helper(x.0) } else { x.0 }
            }
            pub fn run<T>(x: DevArray<T>, c: DevArray<bool>) -> DevArray<T, Config> {
                core::intrinsic::pjrt::launch<Config>(nested<T>, (x, ((), c)))
            }
            pub fn scalar(x: DevArray<u32>, c: DevArray<bool>) -> DevArray<u32, Config> { run(x, c) }
            pub fn default(x: DevArray<f32>) -> DevArray<f32> { core::intrinsic::pjrt::launch(helper, x) }
"#,
        );
    }

    #[test]
    fn roundtrips_device_arrays_and_placement_metadata() {
        roundtrip(
            r#"
            #[placement(devices = "3", layout = "default")]
            pub struct [value] P {}
            pub struct [value] Holder { value: DevArray<[f32; ?, 0], P> }
            pub fn unwrap(x: Holder) -> DevArray<[f32; ?, 0], P> { x.value }
            fn identity<T, P>(x: DevArray<T, P>) -> DevArray<T, P> { x }
            pub fn default(x: DevArray<f32>) -> DevArray<f32> { id_default(x) }
            fn id_default<T, P>(x: DevArray<T, P>) -> DevArray<T, P> { x }
            pub fn marker(x: DefaultPlacement) -> DefaultPlacement { x }
            pub fn scalar(x: DevArray<f32, P>) -> DevArray<f32, P> { identity(x) }
        "#,
        );
    }

    #[test]
    fn roundtrips_pointer_types() {
        roundtrip(
            r#"
            pub struct [value] Pair { first: Ptr<core::ptr::Generic>, second: ConstPtr<core::ptr::Generic> }
            pub fn second(pair: Pair) -> ConstPtr<core::ptr::Generic> { pair.second }
            fn generic<A: AddrSpace>(p: Ptr<A>, q: ConstPtr<A>) -> ConstPtr<A> { q }
            pub fn call(p: Ptr<core::ptr::Generic>, q: ConstPtr<core::ptr::Generic>) -> ConstPtr<core::ptr::Generic> { generic(p, q) }
            pub fn marker(x: core::ptr::Generic) -> core::ptr::Generic { x }
        "#,
        );
    }

    #[test]
    fn roundtrips_array_types() {
        // The `[elem; extents…]` type in parameter and return position;
        // rank-1 and rank-2. The array *ops* have their own round-trip test.
        roundtrip(
            "pub fn id(a: [f64; 8]) -> [f64; 8] { a } \
             pub fn fst(m: [i32; 4, 4], n: [i32; 4, 4]) -> [i32; 4, 4] { m }",
        );
    }

    #[test]
    fn roundtrips_arrays() {
        // All five `array#…` ops; the tabulate/fold kernels are ordinary
        // closures (literal and named) riding the closure grammar.
        roundtrip(
            r#"
            pub fn make() -> [f64; 8] { core::intrinsic::array::tabulate<[f64; 8]>(|i| i as f64) }
            pub fn ones() -> [f64; 8] { core::intrinsic::array::splat<[f64; 8]>(1.0) }
            pub fn s(a: [f64; 8]) -> f64 { core::intrinsic::array::fold(a, 0.0, |acc, x| acc + x) }
            pub fn n(f: (f64, f64) -> f64, a: [f64; 8]) -> f64 { core::intrinsic::array::fold(a, 0.0, f) }
            pub fn b(a: [f64; 8], i: i64, v: f64) -> [f64; 8] {
                core::intrinsic::array::set(a, i, core::intrinsic::array::get(a, i) + v)
            }
            "#,
        );
    }

    #[test]
    fn roundtrips_ffi_items() {
        // The MIR-side FFI carriage: opaque record layouts, import
        // trampolines, wrapper/hook textures, and rc glue (the shared
        // record element forces a transparent wrapper + acquire/release).
        roundtrip(
            r#"
            extern "rust" [{ use reussir_rt::collections::vec::Vec as RVec; }];

            #[ffi(rust = "::reussir_rt::collections::vec::Vec")]
            pub struct Vec<T>;

            pub struct Item { value: i64 }

            #[ffi(import)]
            pub fn new<T>() -> Vec<T> [{ RVec::new() }];

            #[ffi(import)]
            pub fn push<T>(v: Vec<T>, x: T) -> Vec<T> [{ RVec::push(v, x) }];

            pub fn use_it() -> Vec<Item> { push(new<Item>(), Item { value: 1 }) }
            "#,
        );
    }

    #[test]
    fn roundtrips_per_texture_release_bindings() {
        let text = concat!(
            "ffi import @entry = @boundary \"import\" bindings(@item_ffi_release);\n\n",
            "ffi texture @hook \"drop\" bindings(@nested_ffi_release, @item_ffi_release);\n",
        );
        with_tcx(|tcx| {
            let parsed = parse_program(tcx, text).unwrap();
            let program = &parsed.program;
            assert_eq!(
                program.symbol(program.ffi_imports[0].release_bindings[0]),
                "item_ffi_release"
            );
            assert_eq!(program.ffi_textures[0].release_bindings.len(), 2);
            let printed = Printer::new(&parsed.defs, &parsed.names).program(program);
            assert_eq!(printed, text);
            let reparsed = parse_program(tcx, &printed).unwrap();
            assert_eq!(
                Printer::new(&reparsed.defs, &reparsed.names).program(&reparsed.program),
                text
            );
        });
    }

    #[test]
    fn roundtrips_ffi_trait_glue() {
        let text = concat!(
            "record @_RC3Key : shared struct #Key { \"value\": i64 };\n\n",
            "ffi trait glue @_RC3Key_ffi_eq = @_RC11semantic_eq : #Key => u8;\n\n",
            "ffi trait glue @_RC3Key_ffi_cmp = @_RC12semantic_cmp : #Key => i8;\n",
        );

        with_tcx(|tcx| {
            let parsed = parse_program(tcx, text).expect("parse trait glue");
            assert_eq!(parsed.program.ffi_trait_glue.len(), 2);
            let [eq, cmp] = parsed.program.ffi_trait_glue.as_slice() else {
                unreachable!()
            };
            assert_eq!(parsed.program.symbol(eq.entry), "_RC3Key_ffi_eq");
            assert_eq!(parsed.program.symbol(eq.target), "_RC11semantic_eq");
            assert_eq!(parsed.program.symbol(cmp.entry), "_RC3Key_ffi_cmp");
            assert_eq!(parsed.program.symbol(cmp.target), "_RC12semantic_cmp");
            assert_eq!(eq.ty, cmp.ty);
            assert!(matches!(
                *eq.ret.kind(),
                crate::semi::ty::TyKind::Int(crate::semi::ty::IntTy::Unsigned(8))
            ));
            assert!(matches!(
                *cmp.ret.kind(),
                crate::semi::ty::TyKind::Int(crate::semi::ty::IntTy::Signed(8))
            ));

            let printed = Printer::new(&parsed.defs, &parsed.names).program(&parsed.program);
            assert_eq!(printed, text);
            let reparsed = parse_program(tcx, &printed).expect("re-parse trait glue");
            let printed_again =
                Printer::new(&reparsed.defs, &reparsed.names).program(&reparsed.program);
            assert_eq!(printed_again, printed);
        });
    }

    #[test]
    fn roundtrips_cells() {
        roundtrip(
            r#"
            struct [value] Boxed<T> { value: Cell<T> }
            pub fn use_cell(c: Cell<i64>) -> Cell<i64> {
                c
            }
            pub fn nested(c: Cell<Cell<i64>>) -> Cell<Cell<i64>> {
                c
            }
            pub fn use_refcell(c: RefCell<i64>) -> RefCell<i64> {
                c
            }
            pub fn mixed(c: Cell<RefCell<i64>>) -> Cell<RefCell<i64>> {
                c
            }
            "#,
        );
    }

    #[test]
    fn roundtrips_arcs() {
        roundtrip(
            r#"
            pub struct Data { value: i64 }
            pub enum Opt<T> { None, Some(T) }
            fn generic<T>(a: T) -> T { a }
            pub fn use_arc(a: Arc<Data>) -> Arc<Data> {
                generic(a)
            }
            pub fn maybe(a: Nullable<Arc<Data>>) -> Nullable<Arc<Data>> {
                a
            }
            pub fn make(v: i64) -> Arc<Data> {
                Arc<Data> { value: v }
            }
            pub fn make_some() -> Arc<Opt<i64>> {
                Arc<Opt<i64>>::Some(1)
            }
            pub fn read(a: Arc<Data>) -> i64 {
                a.value
            }
            pub fn get(o: Arc<Opt<i64>>) -> i64 {
                match o {
                    Opt::Some(x) => x,
                    Opt::None => 0
                }
            }
            "#,
        );
    }

    #[test]
    fn roundtrips_transform_metadata() {
        roundtrip_with_locations(
            "#[transform_anchor]\n\
             pub fn transform(transform_anchor: i32) -> i32 { transform_anchor }\n\
             transform [{\n  transform.yield\n}];",
        );
    }

    #[test]
    fn roundtrips_inline_functions() {
        roundtrip_with_locations(
            "#[inline] pub fn next(inline: i32) -> i32 { inline + 1 }\n\
             #[inline(substitution)] pub fn last(substitution: i32) -> i32 { substitution - 1 }",
        );
    }

    #[test]
    fn roundtrips_cold_functions() {
        roundtrip_with_locations(
            "#[cold] pub fn next(cold: i32) -> i32 { cold + 1 }\n\
             #[cold] #[inline] pub fn last(x: i32) -> i32 { x - 1 }",
        );
    }

    #[test]
    fn roundtrips_exported_functions() {
        roundtrip(
            "fn inner(mono_exported: i32) -> i32 { mono_exported }\n\
             pub fn outer<T>(x: T) -> i32 { inner(1) }",
        );
    }

    #[test]
    fn roundtrips_quoted_names() {
        roundtrip(
            "pub struct [value] S { cafe\u{301}: i64 } \
             pub enum E { V { cafe\u{301}: i64 }, W } \
             pub fn f(s: S, e: E) -> i64 { s.cafe\u{301} } \
             extern \"C\" trampoline \"a\\\"b\" = f;",
        );
    }

    #[test]
    fn roundtrips_math_intrinsics() {
        roundtrip(
            "pub fn f(x: f64) -> f64 { \
             core::intrinsic::math::sqrt(core::intrinsic::math::powf(x, 2.0, 127), 0) }",
        );
    }

    #[test]
    fn roundtrips_a_scalar_function() {
        roundtrip(
            "pub fn fib(n: u64) -> u64 { \
             let m = n + 1; \
             if n <= 1 { m } else { fib(n - 1) + fib(n - 2) } }",
        );
    }

    /// The empty else-block synthesized for an `if` without `else` survives
    /// the MIR textual round-trip.
    #[test]
    fn roundtrips_if_without_else() {
        roundtrip("pub fn noop() { } pub fn tick(n: u64) { if n > 1 { noop() } }");
    }

    #[test]
    fn roundtrips_records_and_projection() {
        // Exercises `@Pair{..}` constructors, the `Pair` record type, and
        // `proj(.., 0)`.
        roundtrip(
            "pub struct Pair { a: i32, b: i32 } \
             pub fn mk(x: i32, y: i32) -> Pair { Pair { a: x, b: y } } \
             pub fn fst(p: Pair) -> i32 { p.a }",
        );
    }

    #[test]
    fn roundtrips_regional_flex_signature() {
        // Exercises a turbofished, capability-prefixed record type:
        // `[flex] TestCell::<i32>`.
        roundtrip(
            "pub struct [regional] TestCell<T> { v: T, next: [field] TestCell<T> } \
             regional fn id(c: [flex] TestCell<i32>) -> i32 { 0 }",
        );
    }

    #[test]
    fn roundtrips_a_match() {
        // Exercises `match`, a ctor `switch scrut { #0 => {..} #1 => {..} }`,
        // a pattern binding (`v1=scrut.0`), and a leaf body. Each variant prints
        // with its mangled payload symbol (`@_RNv… Name(..)`), which must re-parse.
        roundtrip(
            "pub enum Opt { None, Some(i32) } \
             pub fn unwrap(o: Opt) -> i32 { \
             match o { Opt::None => 0, Opt::Some(x) => x } }",
        );
    }

    #[test]
    fn roundtrips_a_generic_enum_construction() {
        // A monomorphized generic enum: its instantiated variant payload symbols
        // carry the type arguments on the record (`Opt<i32>::Some` →
        // `_RNvI…lE…`), and the `@sym Name(..)` form must survive print → parse.
        roundtrip(
            "pub enum Opt<T> { None, Some(T) } \
             pub fn wrap(x: i32) -> Opt<i32> { Opt::Some(x) }",
        );
    }

    #[test]
    fn roundtrips_a_string_literal() {
        roundtrip("pub fn greet() -> str { \"hi\" }");
    }

    #[test]
    fn roundtrips_char_and_string_patterns() {
        roundtrip(
            r#"pub fn char_pick(c: char) -> i32 { match c { 'x' => 1, '\n' => 2, _ => 0 } }
               pub fn str_pick(s: str) -> i32 { match s { "hi" => 1, "bye" => 2, _ => 0 } }"#,
        );
    }

    #[test]
    fn roundtrips_an_int_match() {
        // Exercises an int `switch` with a `_` default arm.
        roundtrip(
            "pub fn classify(n: i32) -> i32 { \
             match n { 0 => 10, 1 => 20, _ => 30 } }",
        );
    }

    #[test]
    fn roundtrips_regional_generics() {
        // Mono'd regional record type + flex capability in a signature.
        roundtrip(
            "pub struct [regional] TestCell<T> { v: T, next: [field] TestCell<T> } \
             regional fn foo<T>(bar: [flex] T) -> i32 { 0 } \
             regional fn use_ok(c: [flex] TestCell<i32>) -> i32 { foo(c) }",
        );
    }

    #[test]
    fn roundtrips_an_integral_float() {
        // `1.0` must print with its point (else it re-lexes as an int).
        roundtrip("pub fn f() -> f64 { 1.0 }");
    }

    #[test]
    fn roundtrips_a_unicode_identifier() {
        // Source identifiers can be Unicode (XID); they print verbatim and the
        // lexer must accept them.
        roundtrip("pub fn f(\u{3b1}: i32) -> i32 { \u{3b1} }");
        // A letter that is new in Unicode 17.
        roundtrip("pub struct \u{323b0} { x: i32 } pub fn f(a: \u{323b0}) -> i32 { a.x }");
    }

    #[test]
    fn roundtrips_a_zero_arg_closure() {
        // A parameterless closure has type `() -> ret`; the closure-type grammar
        // must accept zero parameters.
        roundtrip("pub fn f(n: i32) -> i32 { (|| n)() }");
    }

    #[test]
    #[should_panic(expected = "Unicode scalar value")]
    fn rejects_surrogate_char_atoms() {
        // `char#<n>` in machine-emitted IR must be a valid Unicode scalar
        // value; U+D800 is a surrogate.
        raw::char_scalar(&crate::literal::Integer::from(0xD800u32));
    }

    #[test]
    fn rejects_string_table_token_mismatch() {
        let err = parse_raw(r#"str#0#0#0#0 = "hi";"#).unwrap_err();
        assert!(err.contains("does not match payload"), "{err}");
    }

    #[test]
    fn rejects_unknown_operations() {
        for op in ["array#none", "tensor#none"] {
            with_tcx(|tcx| {
                let text = format!("fn @f() -> i32 {{ {op}() : i32 }}");
                let error = parse_program(tcx, &text).err().expect("unknown operation");
                assert!(error.contains("operation none"), "{error}");
            });
        }
    }

    #[test]
    fn rejects_positions_without_a_table_entry() {
        let [a, b, c, d] = StringToken::from_text("text").words();
        let token = format!("str#{a}#{b}#{c}#{d}");
        let func = format!("fn @f(v0 (s): Nullable<str>) -> str {{ {token} : str }}");
        let text = format!("{token} = \"text\"; {func}");
        let changes: [(fn(&mut Tables<raw::Ty>), &str); 4] = [
            (|tables| tables.names.clear(), "name 0"),
            (|tables| tables.strings.clear(), "string literal 0"),
            (|tables| tables.tys.truncate(1), "type 1"),
            // `Nullable<str>` comes before `str`.
            (|tables| tables.tys.reverse(), "type 0"),
        ];
        for (change, expected) in changes {
            with_tcx(|tcx| {
                let mut raw = parse_raw(&text).expect("parse");
                change(&mut raw.tables);
                let error = build_program(tcx, &raw).err().expect("incomplete tables");
                assert!(error.contains(expected), "{error}");
            });
        }
    }

    #[test]
    fn while_state_roundtrips() {
        roundtrip("pub fn while() -> u64 { 1 }");
        roundtrip(
            "pub fn f(n: u64) -> (u64, (u64, ())) { while [i = 0, pair = (1, ())] (i < n) { (i + 1, (pair.0 + i, ())) } }",
        );
        roundtrip("pub fn f() { while [] (false) { () } }");
    }
    #[test]
    fn rejects_inconsistent_while_annotations() {
        crate::with_tcx(|tcx| {
            for text in [
                "pub fn @f() -> i64 { while [v0 = 0 : i64] (0 : i64) { 0 : i64 } : i64 }",
                "pub fn @f() -> i64 { while [v0 = 0 : i64] (true : bool) { true : bool } : i64 }",
                "pub fn @f() -> bool { while [v0 = 0 : i64] (true : bool) { 0 : i64 } : bool }",
            ] {
                assert!(
                    parse_program(tcx, text).is_err(),
                    "accepted malformed while: {text}"
                );
            }
        });
    }
}
