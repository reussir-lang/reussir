//! Re-intern pass: rebuild the (owned) HIR from the `raw` AST the grammar
//! produces. The MIR twin is [`crate::full::mir::build`]; the HIR differs in that
//! expressions are owned (`Box`/`Vec`, no arena), calls resolve a `#path` to a
//! fresh [`DefId`], and functions/types carry generics (`$n`) but no inference
//! holes (a fully elaborated HIR has none).
//!
//! Each entry of the tables becomes a value of the compiler at its first use. A
//! type with a type parameter is made again for each item, because the table has
//! only the position of the parameter in the list of the item.
//!
//! Value-sound modulo arena re-interning, exactly as on the MIR side: every
//! node's type is read from the printed annotation. Crucially the IR's cross
//! references live in the text as **qualified `#path`s**, not `DefId`s — a
//! `DefId` is only a session-local handle reconstructed here (resolve-or-declare,
//! so a definition and its forward call sites agree), which is what keeps the
//! representation stable as multi-file resolution arrives.

use reussir_syntax::kind::{InternKey, Resolver, TokenKey};
use reussir_syntax::source::FileId;
use reussir_syntax::{SessionInterner, SharedInterner};
use rustc_hash::FxHashMap;
use smallvec::SmallVec;

use crate::intrinsic::{ArrayFn, TensorFn};
use crate::ir_lex::lex;
use crate::ir_table::{NameId, PathId, PerEntry, Segments, TableBuilder, Tables, TokenId, TyId};
use crate::semi::const_eval::ConstValue;
use crate::semi::ctxt::{
    DefaultCap, FfiImport, FfiPrelude, Record, RecordFields, TrampolineRoot, TransformScript,
    Variant,
};
use crate::semi::hir::grammar as hir_ir;
use crate::semi::hir::raw;
use crate::semi::hir::{
    ArithOp, Bound, BoundPath, ClosureExpr, CmpOp, DecisionTree, Expr, ExprId, ExprKind, Function,
    ImplText, IntRange, PatVarRef, SwitchCases, TraitConstText, TraitMethodText, TraitText,
    TraitTypeText, VarId,
};
use crate::semi::resolve::{DefKind, DefTable};
use crate::semi::ty::{DefId, Flexivity, FpTy, GenericId, IntTy, Ty, TyCtxt, TyKind};
use crate::surface::{self, RecordKind};
use crate::utils::string::StringToken;

/// A parsed HIR program plus the fresh tables needed to re-print and resume it.
/// Carries exactly the pieces monomorphization reads — the elaborated functions,
/// the record declarations, and the trampoline roots — so it can be fed to
/// [`crate::full::mono::monomorphize`] via a `MonoInput`.
pub struct Parsed<'tcx> {
    pub drop_order: Option<crate::drop_order::DropOrder>,
    /// The `.rri` interface header when the dump is a package interface;
    /// `None` for a plain HIR program. Gating (format/producer/package
    /// checks, and rejecting a header where a program is expected) is the
    /// caller's job.
    pub header: Option<raw::InterfaceHeader>,
    pub funcs: Vec<Function<'tcx>>,
    /// Trait items, print-ready; the extern reload resolves them into the
    /// session `TraitDb`.
    pub traits: Vec<TraitText<'tcx>>,
    /// Impl items, print-ready (method paths unresolved strings).
    pub impls: Vec<ImplText<'tcx>>,
    /// `#[lang("…")]` markers by (this dump's) def — records and traits.
    pub lang: FxHashMap<DefId, crate::semi::lang::LangItem>,
    pub transform_anchors: Vec<DefId>,
    pub transform_scripts: Vec<TransformScript>,
    /// The `#[requires]` markers of an interface: the optional features each
    /// function needs.
    pub requirements: FxHashMap<DefId, crate::feature::FeatureSet>,
    pub strings: Vec<(StringToken, String)>,
    pub records: FxHashMap<DefId, Record<'tcx>>,
    pub trampolines: Vec<TrampolineRoot<'tcx>>,
    pub ffi_imports: FxHashMap<DefId, FfiImport>,
    pub ffi_preludes: Vec<FfiPrelude>,
    pub defs: DefTable,
    pub names: Names,
    /// Serialized bounds per generic binder (`$0 (T): Num`), keyed by the
    /// dump's `$n` ids — machine emissions number generics globally (one
    /// elaborator table), so the map is collision-free; a hand-written dump
    /// that reuses an id across items with different bounds is
    /// last-write-wins. Empty entries are omitted.
    pub generic_bounds: FxHashMap<GenericId, Vec<Bound>>,
    /// The dump's source-file table, in id order: each file's display name.
    /// Item/expr spans are byte offsets into these files (by [`FileId`] =
    /// table index); a `<bracketed>` name is virtual (content not on disk).
    /// Empty for a dump printed without locations.
    pub files: Vec<String>,
}

/// A fresh `TokenKey` interner for source names and `#path` segments.
#[derive(Default)]
pub struct Names {
    strings: Vec<String>,
    map: FxHashMap<String, TokenKey>,
}

impl Names {
    /// Every interned string, densely indexed by key — the extern declare
    /// pass re-interns the whole table into the consumer's interner (see
    /// [`crate::semi::externs`]).
    pub fn entries(&self) -> &[String] {
        &self.strings
    }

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

impl reussir_syntax::Interner<TokenKey> for Names {
    type Error = std::convert::Infallible;

    fn try_get_or_intern(&mut self, text: &str) -> Result<TokenKey, Self::Error> {
        Ok(self.intern(text))
    }

    fn get_or_intern(&mut self, text: &str) -> TokenKey {
        self.intern(text)
    }
}

impl Resolver<TokenKey> for Names {
    fn try_resolve(&self, key: TokenKey) -> Option<&str> {
        self.strings
            .get(key.into_u32() as usize)
            .map(String::as_str)
    }
}

impl<'tcx> Parsed<'tcx> {
    /// Rebuild a session [`TraitDb`] from this dump's trait items, for
    /// pipeline re-entry: register the builtins (their names intern into
    /// this dump's own key space), then the dump's traits (two passes, so a
    /// forward super-reference resolves) and impls. Dump-global generic ids
    /// carry over unchanged, exactly like everywhere else in a re-entry.
    ///
    /// [`TraitDb`]: crate::semi::traits::TraitDb
    pub fn rebuild_traits(&mut self, tcx: &TyCtxt<'tcx>) -> crate::semi::traits::TraitDb<'tcx> {
        use crate::semi::traits::builtins::Builtins;
        use crate::semi::traits::def::MethodSig;
        use crate::semi::traits::{
            AssocConstDef, AssocTyDef, ImplDef, ImplId, Obligation, TraitDef, TraitId, TraitRef,
        };

        let mut db = crate::semi::traits::TraitDb::new();
        // The builtins live at the crate root, whatever module the dump's
        // last item left current.
        self.defs.set_module(Vec::new());
        let _ = Builtins::register(&mut db, &mut self.defs, &mut self.names, tcx);
        let lookup_trait = |names: &mut Names, defs: &DefTable, path: &str| {
            let segs: Vec<TokenKey> = path.split("::").map(|s| names.intern(s)).collect();
            defs.lookup_trait(&segs)
        };
        for t in &self.traits {
            if db.trait_by_def(t.def).is_some() {
                continue;
            }
            let id = TraitId(db.traits_len() as u32);
            let (&(self_param, _), params) = t
                .generics
                .split_first()
                .expect("trait binders carry `Self` first");
            let params: Vec<(TokenKey, GenericId)> = params
                .iter()
                .map(|(g, name)| (self.names.intern(name.as_deref().unwrap_or("_")), *g))
                .collect();
            db.add_trait(TraitDef {
                id,
                def: t.def,
                visibility: if t.is_pub {
                    surface::Visibility::Public
                } else {
                    surface::Visibility::Private
                },
                sealed: t.sealed,
                self_param,
                params,
                supertraits: Vec::new(),
                methods: Vec::new(),
                assoc_tys: Vec::new(),
                assoc_consts: Vec::new(),
                span: t.span,
                file: t.file,
            });
        }
        for t in &self.traits {
            let Some(id) = db.trait_by_def(t.def) else {
                continue;
            };
            let supertraits: Vec<TraitRef<'tcx>> = t
                .supers
                .iter()
                .filter_map(|(path, args)| {
                    let def = lookup_trait(&mut self.names, &self.defs, path)?;
                    Some(TraitRef {
                        trait_id: db.trait_by_def(def)?,
                        args: args.clone(),
                    })
                })
                .collect();
            let assoc_tys: Vec<AssocTyDef<'tcx>> = t
                .types
                .iter()
                .map(|a| AssocTyDef {
                    name: self.names.intern(&a.name),
                    default: a.default,
                    span: a.span,
                })
                .collect();
            let assoc_consts: Vec<AssocConstDef<'tcx>> = t
                .consts
                .iter()
                .map(|c| AssocConstDef {
                    name: self.names.intern(&c.name),
                    ty: c.ty,
                    default: c.default.clone(),
                    span: c.span,
                })
                .collect();
            let methods: Vec<MethodSig<'tcx>> = t
                .methods
                .iter()
                .map(|m| MethodSig {
                    name: self.names.intern(&m.name),
                    generics: m
                        .generics
                        .iter()
                        .map(|(g, name)| (self.names.intern(name.as_deref().unwrap_or("_")), *g))
                        .collect(),
                    receiver: m.receiver,
                    params: m.params.clone(),
                    ret: m.ret,
                    is_regional: m.regional,
                    is_kernel: m.kernel,
                    span: m.span,
                })
                .collect();
            let def = db.trait_def_mut(id);
            def.supertraits = supertraits;
            def.methods = methods;
            def.assoc_tys = assoc_tys;
            def.assoc_consts = assoc_consts;
        }
        for i in &self.impls {
            let Some(tid) = db.trait_by_def(i.trait_def) else {
                continue;
            };
            let self_ty = i.args[0];
            let Some(assoc_consts) =
                i.assoc_consts_in_order(&db.trait_def(tid).assoc_consts, |n| self.names.intern(n))
            else {
                continue;
            };
            let Some(assoc_tys) =
                i.assoc_tys_in_order(&db.trait_def(tid).assoc_tys, |n| self.names.intern(n))
            else {
                continue;
            };
            let methods: Vec<DefId> = i
                .methods
                .iter()
                .filter_map(|p| {
                    let segs: Vec<TokenKey> = p.split("::").map(|s| self.names.intern(s)).collect();
                    self.defs.lookup_function(&segs)
                })
                .collect();
            let where_clauses: Vec<Obligation<'tcx>> = i
                .generics
                .iter()
                .flat_map(|&(g, _)| {
                    self.generic_bounds
                        .get(&g)
                        .map(|bs| {
                            bs.iter()
                                .filter_map(|b| {
                                    let def = lookup_trait(
                                        &mut self.names,
                                        &self.defs,
                                        &b.trait_path().to_string(),
                                    )?;
                                    Some(Obligation::Trait(TraitRef {
                                        trait_id: db.trait_by_def(def)?,
                                        args: vec![tcx.mk_generic(g)],
                                    }))
                                })
                                .collect::<Vec<_>>()
                        })
                        .unwrap_or_default()
                })
                .collect();
            let id = ImplId(db.impls_len() as u32);
            db.add_impl(ImplDef {
                id,
                generics: i.generics.iter().map(|&(g, _)| g).collect(),
                trait_ref: TraitRef {
                    trait_id: tid,
                    args: i.args.clone(),
                },
                self_ty,
                where_clauses,
                methods,
                assoc_consts,
                assoc_tys,
                span: i.span,
                file: i.file,
            });
        }
        db
    }

    /// Rebuild the per-generic bound environment this dump serialized, dense
    /// by [`GenericId`] — the same table an elaborated session hands
    /// monomorphization ([`crate::semi::ctxt::Ctxt::generics`]).
    ///
    /// A binder's declared bounds are not just checking material: they decide
    /// which comparison bridges a PolyFFI texture renders and which traits the
    /// interface export closure ships. Resuming without them is not a
    /// conservative choice — it silently produces a *different* program. Pass
    /// the [`TraitDb`] this dump's [`rebuild_traits`] returned, so bound paths
    /// resolve against the same trait identities.
    ///
    /// Bounds naming a trait this dump does not carry are dropped: the
    /// serialized program never mentioned it, so nothing downstream can select
    /// through it either.
    ///
    /// [`TraitDb`]: crate::semi::traits::TraitDb
    /// [`rebuild_traits`]: Self::rebuild_traits
    pub fn rebuild_generic_env(
        &mut self,
        db: &crate::semi::traits::TraitDb<'tcx>,
    ) -> Vec<crate::semi::ctxt::GenericInfo> {
        use crate::semi::ctxt::GenericInfo;

        // Binder names live on the items, the bounds in their own table; a
        // generic that appears in neither still needs a dense slot.
        let mut names: FxHashMap<GenericId, TokenKey> = FxHashMap::default();
        let item_binders = self
            .funcs
            .iter()
            .map(|f| f.generics.as_slice())
            .chain(self.records.values().map(|r| r.ty_params.as_slice()));
        for &(name, g) in item_binders.flatten() {
            names.insert(g, name);
        }
        for t in &self.traits {
            let methods = t.methods.iter().map(|m| &m.generics);
            for (g, name) in methods.flatten().chain(&t.generics) {
                names.insert(*g, self.names.intern(name.as_deref().unwrap_or("_")));
            }
        }
        let len = names
            .keys()
            .chain(self.generic_bounds.keys())
            .map(|g| g.0 as usize + 1)
            .max()
            .unwrap_or(0);
        let anonymous = self.names.intern("_");
        let mut env: Vec<GenericInfo> = (0..len)
            .map(|i| GenericInfo {
                name: names
                    .get(&GenericId(i as u32))
                    .copied()
                    .unwrap_or(anonymous),
                bounds: Vec::new(),
            })
            .collect();
        for (&g, bounds) in &self.generic_bounds {
            let Some(slot) = env.get_mut(g.0 as usize) else {
                continue;
            };
            slot.bounds = bounds
                .iter()
                .filter_map(|b| {
                    let segs: Vec<TokenKey> = b
                        .trait_path()
                        .to_string()
                        .split("::")
                        .map(|s| self.names.intern(s))
                        .collect();
                    db.trait_by_def(self.defs.lookup_trait(&segs)?)
                })
                .collect();
        }
        env
    }
}

/// Parse `text` into a fresh HIR program (interning types into `tcx`).
pub fn parse_program<'tcx>(tcx: &TyCtxt<'tcx>, text: &str) -> Result<Parsed<'tcx>, String> {
    build_program(tcx, &parse_raw(text)?)
}

/// Parse `text` into the raw tree.
pub fn parse_raw(text: &str) -> Result<raw::Program, String> {
    let mut tables = TableBuilder::default();
    let (header, drop_order, items) = hir_ir::ProgramParser::new()
        .parse(&mut tables, &mut Vec::new(), lex(text))
        .map_err(|e| format!("{e:?}"))?;
    let tables = tables.finish()?;
    Ok(raw::Program::from_items(header, drop_order, items, tables))
}

/// Rebuild the HIR from the raw tree (interning types into `tcx`).
pub fn build_program<'tcx>(tcx: &TyCtxt<'tcx>, raw: &raw::Program) -> Result<Parsed<'tcx>, String> {
    build(tcx, raw, Some(&raw.bodies))
}

/// Rebuild all but the bodies of the functions. Use [`build_body`] for these.
pub(super) fn build_declarations<'tcx>(
    tcx: &TyCtxt<'tcx>,
    raw: &raw::Program,
) -> Result<Parsed<'tcx>, String> {
    build(tcx, raw, None)
}

/// Make the body of one function from the tables of its interface. The names and
/// the items in the result are those of `session`. `generics` are the type
/// parameters of the function.
pub(in crate::semi) fn build_body<'tcx>(
    tcx: &TyCtxt<'tcx>,
    session: SessionSpace<'_>,
    tables: &Tables<raw::Ty>,
    made: &mut Made<'tcx>,
    generics: impl IntoIterator<Item = GenericId>,
    body: &raw::Expr,
) -> Result<Expr<'tcx>, String> {
    let mut builder = Builder::new(tcx, tables, made, session);
    let body = builder.in_scope(generics, |b| b.expr(body));
    match builder.error {
        Some(error) => Err(error),
        None => Ok(body),
    }
}

/// Without `bodies`, a function of the result has no body.
fn build<'tcx>(
    tcx: &TyCtxt<'tcx>,
    raw: &raw::Program,
    bodies: Option<&[raw::FuncBody]>,
) -> Result<Parsed<'tcx>, String> {
    for r in &raw.records {
        if r.launch.is_some() && r.placement.is_none() {
            return Err("launch configuration requires a placement marker".into());
        }
        if r.placement.is_some()
            && (!matches!(r.default_cap, raw::DefaultCap::Value)
                || !r.generics.is_empty()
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
    for r in &raw.records {
        if let Some(id) = file_ref_check(&files, r.file) {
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
    let strings = raw.tables.string_literals();
    let mut made = Made::new(&raw.tables);
    let mut b = Builder {
        bodies,
        has_locations: !files.is_empty(),
        ..Builder::new(tcx, &raw.tables, &mut made, FileSpace::default())
    };
    // Records first so their `DefId`s exist before function bodies reference them.
    let records: FxHashMap<DefId, Record<'tcx>> = raw
        .records
        .iter()
        .map(|r| b.item(&r.generics, |b, ids| b.record(r, ids)))
        .collect();
    let traits: Vec<TraitText<'tcx>> = raw
        .traits
        .iter()
        .map(|t| b.item(&t.generics, |b, ids| b.trait_text(t, ids)))
        .collect();
    // Lang markers: resolve names against this compiler's item set — an
    // unknown name means the dump came from a newer compiler.
    let mut lang: FxHashMap<DefId, crate::semi::lang::LangItem> = FxHashMap::default();
    let mut mark = |def: DefId, marker: &str| {
        crate::semi::lang::LangItem::from_name(marker)
            .map(|item| {
                lang.insert(def, item);
            })
            .ok_or_else(|| {
                format!("unknown lang item `{marker}`; this interface needs a newer compiler")
            })
    };
    for r in &raw.records {
        if let Some(marker) = r.lang.as_deref() {
            mark(b.record_def(r.path), marker)?;
        }
    }
    for t in &raw.traits {
        if let Some(marker) = t.lang.as_deref() {
            mark(b.trait_item_def(t.path), marker)?;
        }
    }
    for f in &raw.funcs {
        if let Some(marker) = f.lang.as_deref() {
            mark(b.function_def(f.path), marker)?;
        }
    }
    let impls: Vec<ImplText<'tcx>> = raw
        .impls
        .iter()
        .map(|i| b.item(&i.generics, |b, ids| b.impl_text(i, ids)))
        .collect();
    let funcs: Vec<Function<'tcx>> = raw
        .funcs
        .iter()
        .map(|f| b.item(&f.generics, |b, ids| b.func(f, ids)))
        .collect();
    let transform_anchors = raw
        .funcs
        .iter()
        .zip(&funcs)
        .filter_map(|(raw, func)| raw.transform_anchor.then_some(func.def))
        .collect();
    let mut requirements = FxHashMap::default();
    for (raw, func) in raw.funcs.iter().zip(&funcs) {
        let mut needed = crate::feature::FeatureSet::EMPTY;
        for name in &raw.requires {
            let feature = crate::feature::Feature::from_name(name)
                .ok_or_else(|| format!("unknown feature `{name}` in `#[requires]`"))?;
            needed.insert(feature);
        }
        if !needed.is_empty() {
            requirements.insert(func.def, needed);
        }
    }
    let ffi_imports: FxHashMap<DefId, FfiImport> = raw
        .funcs
        .iter()
        .zip(&funcs)
        .filter_map(|(raw, func)| match b.body(raw)? {
            raw::FuncBody::Ffi(body) => Some((
                func.def,
                FfiImport {
                    body: body.clone(),
                    span: span_of(raw.span),
                    file: b.file_of(raw.file),
                },
            )),
            raw::FuncBody::Expr(_) => None,
        })
        .collect();
    let ffi_preludes: Vec<FfiPrelude> = raw
        .ffi_preludes
        .iter()
        .map(|p| FfiPrelude {
            body: p.body.clone(),
            span: span_of(p.span),
            file: b.file_of(p.file),
        })
        .collect();
    let transform_scripts = raw
        .transforms
        .iter()
        .map(|script| TransformScript {
            body: script.body.clone(),
            span: span_of(script.span),
            file: b.file_of(script.file),
        })
        .collect();
    let trampolines = raw.trampolines.iter().map(|t| b.trampoline(t)).collect();
    if let Some(error) = b.error.take() {
        return Err(error);
    }
    Ok(Parsed {
        drop_order: raw.drop_order,
        header: raw.header.clone(),
        funcs,
        traits,
        impls,
        lang,
        transform_anchors,
        transform_scripts,
        requirements,
        strings,
        records,
        trampolines,
        ffi_imports,
        ffi_preludes,
        defs: b.space.defs,
        names: b.space.names,
        generic_bounds: b.generic_bounds,
        files,
    })
}

/// Where a builder gets the keys of the names and the defs of the items.
trait Space {
    fn key(&mut self, name: &str) -> TokenKey;

    /// The item with this path, or `None` if there is none.
    fn item(&mut self, kind: DefKind, path: &[TokenKey]) -> Option<DefId>;
}

/// The names and the items of one file. The first use of an item declares it.
#[derive(Default)]
struct FileSpace {
    names: Names,
    defs: DefTable,
}

impl Space for FileSpace {
    fn key(&mut self, name: &str) -> TokenKey {
        self.names.intern(name)
    }

    fn item(&mut self, kind: DefKind, path: &[TokenKey]) -> Option<DefId> {
        Some(self.defs.lookup_or_declare(kind, path))
    }
}

/// The names and the items of a session, in which all items are declared.
#[derive(Clone, Copy)]
pub(in crate::semi) struct SessionSpace<'a> {
    pub interner: &'a SessionInterner,
    pub defs: &'a DefTable,
}

impl Space for SessionSpace<'_> {
    fn key(&mut self, name: &str) -> TokenKey {
        self.interner.intern(name)
    }

    fn item(&mut self, kind: DefKind, path: &[TokenKey]) -> Option<DefId> {
        self.defs.lookup(kind, path)
    }
}

/// What a builder made from the entries of the tables.
pub(in crate::semi) struct Made<'tcx> {
    /// By [`TyId`].
    tys: Vec<Option<Ty<'tcx>>>,
    keys: PerEntry<NameId, TokenKey>,
    functions: PerEntry<PathId, DefId>,
    records: PerEntry<PathId, DefId>,
    traits: PerEntry<PathId, DefId>,
}

impl Made<'_> {
    pub fn new(tables: &Tables<raw::Ty>) -> Self {
        Self {
            tys: vec![None; tables.tys.len()],
            keys: PerEntry::new(tables.names.len()),
            functions: PerEntry::new(tables.paths.len()),
            records: PerEntry::new(tables.paths.len()),
            traits: PerEntry::new(tables.paths.len()),
        }
    }
}

struct Builder<'a, 'tcx, S> {
    /// The first error; the result is not usable then.
    error: Option<String>,
    tcx: &'a TyCtxt<'tcx>,
    tables: &'a Tables<raw::Ty>,
    bodies: Option<&'a [raw::FuncBody]>,
    made: &'a mut Made<'tcx>,
    /// The types in `made` that are valid only in the present scope.
    open_tys: Vec<TyId>,
    /// The type that the builder makes now can use only the entries before this.
    ty_limit: usize,
    /// The type parameters of the present item.
    scope: Vec<GenericId>,
    /// Monotonic counter for fresh [`GenericId`]s.
    next_generic_id: u32,
    space: S,
    /// Bounds collected off every parsed binder (see [`Parsed::generic_bounds`]).
    generic_bounds: FxHashMap<GenericId, Vec<Bound>>,
    /// Monotonic counter for fresh [`ExprId`]s during the rebuild.
    next_expr_id: u32,
    /// Whether the dump has a source-file table.
    has_locations: bool,
}

impl<'a, 'tcx, S: Space> Builder<'a, 'tcx, S> {
    fn new(
        tcx: &'a TyCtxt<'tcx>,
        tables: &'a Tables<raw::Ty>,
        made: &'a mut Made<'tcx>,
        space: S,
    ) -> Self {
        Self {
            error: None,
            tcx,
            tables,
            bodies: None,
            made,
            open_tys: Vec::new(),
            ty_limit: tables.tys.len(),
            scope: Vec::new(),
            next_generic_id: 0,
            space,
            generic_bounds: FxHashMap::default(),
            next_expr_id: 0,
            has_locations: false,
        }
    }

    fn fail(&mut self, error: String) {
        self.error.get_or_insert(error);
    }

    fn text(&mut self, id: NameId) -> &'a str {
        self.tables.name(id).unwrap_or_else(|error| {
            self.fail(error);
            ""
        })
    }

    /// Make an item, or a method of a trait, with its type parameters in scope.
    /// `make` gets their ids.
    fn item<T>(
        &mut self,
        generics: &[raw::Generic],
        make: impl FnOnce(&mut Self, &[GenericId]) -> T,
    ) -> T {
        let ids: SmallVec<[GenericId; 4]> = generics.iter().map(|g| self.generic(g)).collect();
        self.in_scope(ids.iter().copied(), |b| make(b, &ids))
    }

    fn in_scope<T>(
        &mut self,
        generics: impl IntoIterator<Item = GenericId>,
        make: impl FnOnce(&mut Self) -> T,
    ) -> T {
        let outer = self.scope.len();
        self.scope.extend(generics);
        let item = make(self);
        self.scope.truncate(outer);
        for id in self.open_tys.drain(..) {
            self.made.tys[id.index()] = None;
        }
        item
    }

    fn body(&mut self, f: &raw::Func) -> Option<&'a raw::FuncBody> {
        let raw::BodyId(id) = f.body?;
        let body = self.bodies?.get(id as usize);
        if body.is_none() {
            self.fail(format!("body {id} is not in the file"));
        }
        body
    }

    fn path_text(&mut self, id: PathId) -> String {
        self.tables.path(id).unwrap_or_else(|error| {
            self.fail(error);
            String::new()
        })
    }

    fn segments(&mut self, path: PathId) -> Segments<TokenKey> {
        let mut segments = Segments::new();
        let result = self.tables.visit_segments(path, |segment| {
            segments.push(self.key(segment));
            Ok(())
        });
        if let Err(error) = result {
            self.fail(error);
            segments.push(self.space.key(""));
        }
        segments
    }

    fn key(&mut self, id: NameId) -> TokenKey {
        if let Some(key) = self.made.keys.get(id) {
            return key;
        }
        let text = self.text(id);
        let key = self.space.key(text);
        self.made.keys.set(id, key);
        key
    }

    fn token(&mut self, id: TokenId) -> StringToken {
        self.tables.token(id).unwrap_or_else(|error| {
            self.fail(error);
            StringToken::from_words([0; 4])
        })
    }

    /// The file of an item. An item without one belongs to the primary file in
    /// a dump without locations, and to a different package in all others.
    fn file_of(&self, file: Option<u32>) -> FileId {
        match file {
            Some(index) => FileId::from_index(index),
            None if self.has_locations => FileId::UNKNOWN,
            None => FileId::ROOT,
        }
    }

    fn fresh_expr_id(&mut self) -> ExprId {
        let id = ExprId(self.next_expr_id);
        self.next_expr_id += 1;
        id
    }

    /// The def of an item. A definition and its uses give the same def, in any
    /// order.
    fn item_def(&mut self, kind: DefKind, path: PathId) -> DefId {
        let segments = self.segments(path);
        self.space.item(kind, &segments).unwrap_or_else(|| {
            let path = self.path_text(path);
            self.fail(format!("cannot find `{path}`"));
            DefId(u32::MAX)
        })
    }

    fn function_def(&mut self, path: PathId) -> DefId {
        if let Some(def) = self.made.functions.get(path) {
            return def;
        }
        let def = self.item_def(DefKind::Function, path);
        self.made.functions.set(path, def);
        def
    }

    /// The `trait#path#idx(…)` call form and trait items share the id.
    fn trait_item_def(&mut self, path: PathId) -> DefId {
        if let Some(def) = self.made.traits.get(path) {
            return def;
        }
        let def = self.item_def(DefKind::Trait, path);
        self.made.traits.set(path, def);
        def
    }

    fn record_def(&mut self, path: PathId) -> DefId {
        if let Some(def) = self.made.records.get(path) {
            return def;
        }
        let def = self.item_def(DefKind::Record, path);
        self.made.records.set(path, def);
        def
    }

    fn generic(&mut self, g: &raw::Generic) -> GenericId {
        let id = GenericId(self.next_generic_id);
        self.next_generic_id += 1;
        if g.bounds.is_empty() {
            return id;
        }
        let bounds = g.bounds.iter().map(|&path| {
            let path = self.path_text(path);
            let segments = path.split("::").map(str::to_owned).collect();
            Bound::Trait(BoundPath { segments })
        });
        let bounds = bounds.collect();
        self.generic_bounds.insert(id, bounds);
        id
    }

    /// Rebuild a generic binder list (`ty_params`) and its regional subset from
    /// the parsed `$n` / `regional $n` markers.
    fn generics(
        &mut self,
        gs: &[raw::Generic],
        ids: &[GenericId],
    ) -> (Vec<(TokenKey, GenericId)>, Vec<GenericId>) {
        let gs = || gs.iter().zip(ids.iter().copied());
        let ty_params = gs()
            .enumerate()
            .map(|(position, (g, id))| {
                let key = match g.name {
                    Some(name) => self.key(name),
                    None => self.space.key(&format!("${position}")),
                };
                (key, id)
            })
            .collect();
        let regional = gs().filter(|(g, _)| g.regional).map(|(_, id)| id).collect();
        (ty_params, regional)
    }

    /// Rebuild the `Record` metadata mono reads, including the ground field
    /// layout. A struct rebuilds as [`RecordFields::Named`] when its fields carry
    /// names (debug info reads them) and [`RecordFields::Unnamed`] for a tuple.
    fn record(&mut self, r: &raw::Record, ids: &[GenericId]) -> (DefId, Record<'tcx>) {
        let def = self.record_def(r.path);
        let name = self.path_text(r.path);
        let name = self.space.key(&name);
        let (ty_params, regional_generics) = self.generics(&r.generics, ids);
        let kind = match r.kind {
            raw::RecordKind::Struct => RecordKind::StructKind,
            raw::RecordKind::Enum => RecordKind::EnumKind,
        };
        let default_cap = match r.default_cap {
            raw::DefaultCap::Value => DefaultCap::Value,
            raw::DefaultCap::Shared => DefaultCap::Shared,
            raw::DefaultCap::Regional => DefaultCap::Regional,
        };
        let fields = match &r.body {
            raw::RecordBody::Compound(crate::surface::CtorForm::Unit, _) => RecordFields::Unit,
            raw::RecordBody::Compound(crate::surface::CtorForm::Named(()), members) => {
                RecordFields::Named(
                    members
                        .iter()
                        .map(|m| {
                            let name = match m.name {
                                Some(name) => self.key(name),
                                None => self.space.key(""),
                            };
                            (name, self.ty(m.ty), m.is_field, member_vis(m))
                        })
                        .collect(),
                )
            }
            raw::RecordBody::Compound(crate::surface::CtorForm::Tuple, members) => {
                RecordFields::Unnamed(
                    members
                        .iter()
                        .map(|m| (self.ty(m.ty), m.is_field, member_vis(m)))
                        .collect(),
                )
            }
            raw::RecordBody::Variant(variants) => RecordFields::Variants(
                variants
                    .iter()
                    .map(|v| Variant {
                        name: self.key(v.name),
                        form: v
                            .form
                            .map_names(|names| names.iter().map(|&n| self.key(n)).collect()),
                        fields: self.tys(&v.fields),
                    })
                    .collect(),
            ),
            raw::RecordBody::Opaque(_) => RecordFields::Opaque,
        };
        let ffi = match &r.body {
            raw::RecordBody::Opaque(path) => Some(path.clone()),
            _ => None,
        };
        let record = Record {
            def,
            name,
            visibility: if r.is_pub {
                crate::surface::Visibility::Public
            } else {
                crate::surface::Visibility::Private
            },
            ty_params,
            kind,
            default_cap,
            repr_fixed: r.repr_fixed,
            placement: r.placement.clone(),
            launch: r.launch,
            ffi,
            fields: Some(fields),
            regional_generics,
            span: span_of(r.span),
            file: self.file_of(r.file),
        };
        (def, record)
    }

    fn trampoline(&mut self, t: &raw::Tramp) -> TrampolineRoot<'tcx> {
        TrampolineRoot {
            name: self.text(t.name).to_owned(),
            abi: self.text(t.abi).to_owned(),
            target: self.function_def(t.target),
            ty_args: self.tys(&t.ty_args),
            span: span_of(t.span),
            file: self.file_of(t.file),
        }
    }

    fn func(&mut self, f: &raw::Func, ids: &[GenericId]) -> Function<'tcx> {
        let def = self.function_def(f.path);
        let name = self.path_text(f.path);
        let name = self.space.key(&name);
        let (generics, regional_generics) = self.generics(&f.generics, ids);
        let params: Vec<(TokenKey, VarId, Ty<'tcx>)> = f
            .params
            .iter()
            .map(|p| (self.key(p.name), VarId(p.var), self.ty(p.ty)))
            .collect();
        let return_ty = self.ty(f.ret);
        let body = match self.body(f) {
            Some(raw::FuncBody::Expr(b)) => Some(self.expr(b)),
            Some(raw::FuncBody::Ffi(_)) | None => None,
        };
        Function {
            def,
            name,
            visibility: if f.is_pub {
                crate::surface::Visibility::Public
            } else {
                crate::surface::Visibility::Private
            },
            generics,
            regional_generics,
            params,
            return_ty,
            is_regional: f.regional,
            is_kernel: f.kernel,
            inline: f.inline,
            cold: f.cold,
            body,
            span: span_of(f.span),
            file: self.file_of(f.file),
        }
    }

    /// Rebuild a text-view binder list, banking bounds like [`Self::generics`].
    fn text_generics(
        &mut self,
        gs: &[raw::Generic],
        ids: &[GenericId],
    ) -> Vec<(GenericId, Option<String>)> {
        let names = gs
            .iter()
            .map(|g| g.name.map(|name| self.text(name).to_owned()));
        ids.iter().copied().zip(names).collect()
    }

    fn trait_text(&mut self, t: &raw::TraitItem, ids: &[GenericId]) -> TraitText<'tcx> {
        // Declare the def so `#path` references (and the round-trip print)
        // resolve to the same id the call form uses.
        let def = self.trait_item_def(t.path);
        TraitText {
            def,
            is_pub: t.is_pub,
            sealed: t.sealed,
            path: self.path_text(t.path),
            generics: self.text_generics(&t.generics, ids),
            supers: t
                .supers
                .iter()
                .map(|(p, args)| (self.path_text(*p), self.tys(args)))
                .collect(),
            types: t
                .types
                .iter()
                .map(|a| TraitTypeText {
                    name: self.text(a.name).to_owned(),
                    default: a.default.map(|ty| self.ty(ty)),
                    span: span_of(a.span),
                })
                .collect(),
            consts: t
                .consts
                .iter()
                .map(|c| TraitConstText {
                    name: self.text(c.name).to_owned(),
                    ty: self.ty(c.ty),
                    default: c.default.as_ref().map(|v| self.const_value(v)),
                    span: span_of(c.span),
                })
                .collect(),
            methods: t
                .methods
                .iter()
                .map(|m| self.item(&m.generics, |b, ids| b.trait_method(m, ids)))
                .collect(),
            file: self.file_of(t.file),
            span: span_of(t.span),
        }
    }

    fn trait_method(
        &mut self,
        m: &raw::TraitMethodItem,
        ids: &[GenericId],
    ) -> TraitMethodText<'tcx> {
        use crate::semi::traits::def::ReceiverForm;
        TraitMethodText {
            regional: m.regional,
            kernel: m.kernel,
            name: self.text(m.name).to_owned(),
            generics: self.text_generics(&m.generics, ids),
            receiver: match m.receiver {
                raw::RecvForm::Value => Some(ReceiverForm::Value),
                raw::RecvForm::Arc => Some(ReceiverForm::Arc),
                raw::RecvForm::Flex => Some(ReceiverForm::Flex),
                raw::RecvForm::None => None,
            },
            params: self.tys(&m.params),
            ret: self.ty(m.ret),
            span: span_of(m.span),
        }
    }

    fn impl_text(&mut self, i: &raw::ImplItem, ids: &[GenericId]) -> ImplText<'tcx> {
        ImplText {
            trait_def: self.trait_item_def(i.trait_path),
            generics: self.text_generics(&i.generics, ids),
            trait_path: self.path_text(i.trait_path),
            args: self.tys(&i.args),
            types: i
                .types
                .iter()
                .map(|&(name, ty)| (self.text(name).to_owned(), self.ty(ty)))
                .collect(),
            consts: i
                .consts
                .iter()
                .map(|(name, value)| (self.text(*name).to_owned(), self.const_value(value)))
                .collect(),
            methods: i.methods.iter().map(|&path| self.path_text(path)).collect(),
            file: self.file_of(i.file),
            span: span_of(i.span),
        }
    }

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

    fn ty(&mut self, id: TyId) -> Ty<'tcx> {
        if let Some(&Some(ty)) = self.made.tys.get(id.index()) {
            return ty;
        }
        if id.index() >= self.ty_limit {
            self.fail(format!(
                "type {} is not in the table or comes after its use",
                id.index()
            ));
            return self.tcx.mk_unit();
        }
        let limit = std::mem::replace(&mut self.ty_limit, id.index());
        let entry = &self.tables.tys[id.index()];
        let ty = self.new_ty(entry);
        self.ty_limit = limit;
        self.made.tys[id.index()] = Some(ty);
        if ty.any(&mut |ty| matches!(ty.kind(), TyKind::Generic(_))) {
            self.open_tys.push(id);
        }
        ty
    }

    /// Make one entry of the type table.
    fn new_ty(&mut self, t: &raw::Ty) -> Ty<'tcx> {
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
                let fields = self.tys(fields);
                self.tcx.mk_tuple(&fields)
            }
            raw::Ty::Bottom => self.tcx.mk(TyKind::Bottom),
            raw::Ty::Generic(position) => match self.scope.get(*position as usize) {
                Some(&generic) => self.tcx.mk_generic(generic),
                None => {
                    self.fail(format!(
                        "type parameter {position} is not in the list of its item"
                    ));
                    self.tcx.mk_unit()
                }
            },
            raw::Ty::Assoc { path, args, name } => {
                let trait_def = self.trait_item_def(*path);
                let args = self.tys(args);
                self.tcx.mk_assoc(trait_def, self.key(*name), &args)
            }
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
            raw::Ty::Record { cap, path, args } => {
                let def = self.record_def(*path);
                let args = self.tys(args);
                self.tcx.mk_record(def, &args, flexivity(*cap))
            }
            raw::Ty::Closure { params, ret } => {
                let params = self.tys(params);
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
                let payloads = self.tys(payloads);
                self.tcx.mk_future(&payloads)
            }
            raw::Ty::Tensor { elem, dims } => {
                let elem = self.ty(*elem);
                self.tcx.mk_tensor(elem, dims)
            }
        }
    }

    fn tys(&mut self, ids: &[TyId]) -> Vec<Ty<'tcx>> {
        ids.iter().map(|&id| self.ty(id)).collect()
    }

    fn boxed(&mut self, e: &raw::Expr) -> Box<Expr<'tcx>> {
        Box::new(self.expr(e))
    }

    fn exprs(&mut self, es: &[raw::Expr]) -> Vec<Expr<'tcx>> {
        es.iter().map(|e| self.expr(e)).collect()
    }

    /// Lower a typed raw node, always reading its type from `e.ty` (never
    /// invented), so the rebuilt HIR is value-sound modulo type re-interning.
    fn expr(&mut self, e: &raw::Expr) -> Expr<'tcx> {
        let ty = self.ty(e.ty);
        let kind: ExprKind<'tcx> = match &*e.kind {
            raw::Kind::ConstInt(n) => ExprKind::ConstInt(self.tcx.alloc(n.clone())),
            raw::Kind::ConstFloat(f) => ExprKind::ConstFloat(self.tcx.alloc(f.clone())),
            raw::Kind::ConstBool(b) => ExprKind::ConstBool(*b),
            raw::Kind::ConstChar(c) => ExprKind::ConstChar(*c),
            raw::Kind::GlobalStr(token) => ExprKind::GlobalStr(self.token(*token)),
            raw::Kind::ConstSeq(elems) => {
                let elems: Vec<_> = elems.iter().map(|e| self.const_value(e)).collect();
                ExprKind::ConstSeq(self.tcx.alloc(elems).as_slice())
            }
            raw::Kind::Var(v) => ExprKind::Var(VarId(*v)),
            raw::Kind::Poison => ExprKind::Poison,
            raw::Kind::Negate(x) => ExprKind::Negate(self.boxed(x)),
            raw::Kind::Not(x) => ExprKind::Not(self.boxed(x)),
            raw::Kind::Arith(l, op, r) => ExprKind::Arith(self.boxed(l), arith(*op), self.boxed(r)),
            raw::Kind::Cmp(l, op, r) => ExprKind::Cmp(self.boxed(l), cmp(*op), self.boxed(r)),
            raw::Kind::Cast(x, t) => {
                let t = self.ty(*t);
                ExprKind::Cast(self.boxed(x), t)
            }
            raw::Kind::TypeOffset(t) => ExprKind::TypeOffset(self.ty(*t)),
            raw::Kind::If(c, t, f) => ExprKind::If(self.boxed(c), self.boxed(t), self.boxed(f)),
            raw::Kind::RegionRun(x) => ExprKind::RegionRun(self.boxed(x)),
            raw::Kind::Async { captures, body } => {
                let captures = captures
                    .iter()
                    .map(|&(v, t)| (VarId(v), self.ty(t)))
                    .collect();
                ExprKind::Async(ClosureExpr {
                    captures,
                    params: Vec::new(),
                    body: self.boxed(body),
                })
            }
            raw::Kind::Proj(base, path) => ExprKind::Proj(self.boxed(base), path.clone()),
            raw::Kind::Assign(dst, field, src) => {
                ExprKind::Assign(self.boxed(dst), *field, self.boxed(src))
            }
            raw::Kind::Let {
                var,
                name,
                name_span,
                value,
            } => {
                let name = self.key(*name);
                ExprKind::Let {
                    var: VarId(*var),
                    name,
                    span: span_of(*name_span),
                    value: self.boxed(value),
                }
            }
            raw::Kind::Seq(items) => ExprKind::Seq(self.exprs(items)),
            raw::Kind::While {
                state,
                initial,
                condition,
                body,
            } => {
                let initial = self.boxed(initial);
                let condition = self.boxed(condition);
                let body = self.boxed(body);
                if initial.ty != ty
                    || body.ty != ty
                    || !(matches!(condition.ty.kind(), TyKind::Bool)
                        || matches!(condition.ty.kind(), TyKind::Tensor { elem, dims } if dims.is_empty() && matches!(elem.kind(), TyKind::Bool)))
                {
                    self.fail("while state/body types must agree and condition must be bool or rank-zero Tensor<bool>".into());
                }
                ExprKind::While {
                    state: VarId(*state),
                    initial,
                    condition,
                    body,
                }
            }
            raw::Kind::Tuple(items) => {
                let fields = self.exprs(items);
                if !matches!(ty.kind(), TyKind::Tuple(types) if types.len() == fields.len() && types.iter().zip(fields.iter()).all(|(&t, f)| t == f.ty))
                {
                    self.fail(
                        "tuple expression fields do not match its annotated tuple type".into(),
                    );
                }
                ExprKind::Tuple(fields)
            }
            raw::Kind::Launch {
                path,
                ty_args,
                args,
            } => {
                let target = self.function_def(*path);
                ExprKind::Launch {
                    target,
                    ty_args: self.tys(ty_args),
                    args: self.exprs(args),
                }
            }
            raw::Kind::FuncCall {
                regional,
                path,
                ty_args,
                args,
            } => {
                let target = self.function_def(*path);
                ExprKind::FuncCall {
                    target,
                    ty_args: self.tys(ty_args),
                    args: self.exprs(args),
                    regional: *regional,
                }
            }
            raw::Kind::TraitCall {
                path,
                method,
                ty_args,
                args,
            } => {
                let trait_def = self.trait_item_def(*path);
                ExprKind::TraitCall {
                    trait_def,
                    method: *method,
                    ty_args: self.tys(ty_args),
                    args: self.exprs(args),
                }
            }
            raw::Kind::TraitConst {
                path,
                ty_args,
                name,
            } => ExprKind::TraitConst {
                trait_def: self.trait_item_def(*path),
                name: self.key(*name),
                ty_args: self.tys(ty_args),
            },
            raw::Kind::CompoundCall {
                path,
                ty_args,
                args,
            } => {
                let target = self.record_def(*path);
                ExprKind::CompoundCall {
                    target,
                    ty_args: self.tys(ty_args),
                    args: self.exprs(args),
                }
            }
            raw::Kind::VariantCall {
                path,
                ty_args,
                variant,
                args,
            } => {
                let target = self.record_def(*path);
                ExprKind::VariantCall {
                    target,
                    ty_args: self.tys(ty_args),
                    variant: *variant,
                    args: self.exprs(args),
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
                let args = self.exprs(args);
                if let crate::intrinsic::IntrinsicOp::Pjrt { func } = op {
                    if let Err(error) = crate::intrinsic::validate_pjrt(
                        func,
                        ty,
                        &args.iter().map(|e| e.ty).collect::<Vec<_>>(),
                    ) {
                        self.fail(error);
                    }
                }
                ExprKind::Intrinsic { op, args }
            }
            raw::Kind::ArrayOp { op, args } => {
                let name = self.text(*op);
                match ArrayFn::parse(name) {
                    Some(op) => ExprKind::ArrayOp {
                        op,
                        args: self.exprs(args),
                    },
                    None => {
                        self.fail(format!("unknown array operation {name}"));
                        ExprKind::Poison
                    }
                }
            }
            raw::Kind::TensorOp { op, args } => {
                let name = self.text(*op);
                match TensorFn::parse(name) {
                    Some(op) => ExprKind::TensorOp {
                        op,
                        args: self.exprs(args),
                    },
                    None => {
                        self.fail(format!("unknown tensor operation {name}"));
                        ExprKind::Poison
                    }
                }
            }
            raw::Kind::NullableCall(inner) => {
                ExprKind::NullableCall(inner.as_ref().map(|x| self.boxed(x)))
            }
            raw::Kind::ClosureCall { target, args } => {
                let target = self.boxed(target);
                ExprKind::ClosureCall {
                    target,
                    args: self.exprs(args),
                }
            }
            raw::Kind::Closure {
                captures,
                params,
                body,
            } => {
                let captures = captures
                    .iter()
                    .map(|&(v, t)| (VarId(v), self.ty(t)))
                    .collect();
                let params = params
                    .iter()
                    .map(|&(v, t)| (VarId(v), self.ty(t)))
                    .collect();
                let body = self.boxed(body);
                ExprKind::Closure(ClosureExpr {
                    captures,
                    params,
                    body,
                })
            }
            raw::Kind::Match(scrut, tree) => {
                let scrut = self.boxed(scrut);
                ExprKind::Match(scrut, self.tree(tree))
            }
        };
        if let ExprKind::Async(c) = &kind {
            if let Err(error) = crate::async_check::hir(&c.captures, &c.body, ty) {
                self.fail(error);
            }
        }
        if let ExprKind::TensorOp { op, args } = &kind {
            if let Err(error) = crate::async_check::hir_tensor_op(*op, ty, args) {
                self.fail(error);
            }
        }
        Expr {
            kind,
            ty,
            span: span_of(e.span),
            id: self.fresh_expr_id(),
        }
    }

    // ----- decision trees -----

    fn tree(&mut self, t: &raw::Tree) -> DecisionTree<'tcx> {
        match t {
            raw::Tree::Uncovered => DecisionTree::Uncovered,
            raw::Tree::Unreachable => DecisionTree::Unreachable,
            raw::Tree::Leaf { bindings, body } => DecisionTree::Leaf {
                body: self.boxed(body),
                bindings: self.bindings(bindings),
            },
            raw::Tree::Guard {
                bindings,
                guard,
                success,
                failure,
            } => DecisionTree::Guard {
                bindings: self.bindings(bindings),
                guard: self.boxed(guard),
                success: Box::new(self.tree(success)),
                failure: Box::new(self.tree(failure)),
            },
            raw::Tree::Switch { scrutinee, cases } => DecisionTree::Switch {
                scrutinee: PatVarRef(scrutinee.clone()),
                cases: self.cases(cases),
            },
        }
    }

    fn bindings(&mut self, bs: &[raw::Binding]) -> Vec<(VarId, PatVarRef)> {
        bs.iter()
            .map(|(v, path)| (VarId(*v), PatVarRef(path.clone())))
            .collect()
    }

    fn cases(&mut self, c: &raw::Cases) -> SwitchCases<'tcx> {
        match c {
            raw::Cases::Int {
                cases,
                ranges,
                default,
            } => {
                let cases = cases
                    .iter()
                    .map(|case| (self.tcx.alloc(case.value.clone()), self.tree(&case.tree)))
                    .collect();
                let ranges = ranges
                    .iter()
                    .map(|(r, t)| {
                        let range = match r {
                            raw::Range::AtLeast(n) => IntRange::AtLeast(self.tcx.alloc(n.clone())),
                            raw::Range::AtMost(n) => IntRange::AtMost(self.tcx.alloc(n.clone())),
                        };
                        (range, self.tree(t))
                    })
                    .collect();
                SwitchCases::Int {
                    cases,
                    ranges,
                    default: Box::new(self.tree(default)),
                }
            }
            raw::Cases::Bool { if_true, if_false } => SwitchCases::Bool {
                if_true: Box::new(self.tree(if_true)),
                if_false: Box::new(self.tree(if_false)),
            },
            raw::Cases::Char { cases, default } => {
                let cases = cases.iter().map(|(c, t)| (*c, self.tree(t))).collect();
                SwitchCases::Char {
                    cases,
                    default: Box::new(self.tree(default)),
                }
            }
            raw::Cases::Ctor(arms) => {
                SwitchCases::Ctor(arms.iter().map(|t| self.tree(t)).collect())
            }
            raw::Cases::Str { cases, default } => {
                let cases = cases
                    .iter()
                    .map(|(token, t)| (self.token(*token), self.tree(t)))
                    .collect();
                SwitchCases::String {
                    cases,
                    default: Box::new(self.tree(default)),
                }
            }
            raw::Cases::Nullable { non_null, null } => SwitchCases::Nullable {
                non_null: Box::new(self.tree(non_null)),
                null: Box::new(self.tree(null)),
            },
        }
    }
}

fn flexivity(c: raw::Cap) -> Flexivity {
    match c {
        raw::Cap::None => Flexivity::Irrelevant,
        raw::Cap::Flex => Flexivity::Flex,
        raw::Cap::Rigid => Flexivity::Rigid,
        raw::Cap::Regional => Flexivity::Regional,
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

/// A member's `pub` marker as the surface visibility it round-trips.
fn member_vis(m: &raw::Member) -> surface::Visibility {
    if m.is_pub {
        surface::Visibility::Public
    } else {
        surface::Visibility::Private
    }
}

/// A raw `[start..end]` span into the owning item's file.
fn span_of(sp: Option<raw::Span>) -> Option<crate::surface::Span> {
    sp.map(|(start, end)| crate::surface::Span { start, end })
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
    use crate::semi::elaborate;
    use crate::semi::hir::print::Printer;
    use crate::semi::hir::raw;
    use crate::semi::ty::{CellKind, GenericId};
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

    /// Print the elaborated HIR, parse it back, re-print, and assert text
    /// equality.
    fn roundtrip(source: &str) {
        with_tcx(|tcx| {
            let interner = std::sync::Arc::new(reussir_syntax::new_threaded_interner());
            let parse = reussir_syntax::parse_with_interner(source, interner.clone());
            assert!(parse.ok(), "parse errors: {:#?}", parse.errors);
            let prog = surface::program(&parse.root);
            let elab = elaborate(tcx, &prog, &interner);
            assert!(!elab.has_errors(), "elab errors: {:#?}", elab.reports);

            let strings = elab.strings.entries();
            let bounds = elab.bound_names();
            let (traits, impls) =
                crate::semi::hir::trait_texts(&elab.traits, &elab.defs, elab.resolver);
            let lang = elab.lang.declared_by_def();
            let text = Printer::new(&elab.defs, elab.resolver)
                .with_transform_metadata(&elab.transform_anchors, &elab.transform_scripts)
                .with_ffi_metadata(&elab.ffi_preludes, &elab.ffi_imports)
                .with_bounds(&bounds)
                .with_traits(&traits, &impls)
                .with_lang(&lang)
                .program(&elab.elaborated, &strings, &elab.records, &elab.trampolines);
            let parsed = parse_program(tcx, &text).expect("re-parse");
            assert_eq!(parsed.transform_anchors.len(), elab.transform_anchors.len());
            assert_eq!(
                parsed
                    .transform_scripts
                    .iter()
                    .map(|script| &script.body)
                    .collect::<Vec<_>>(),
                elab.transform_scripts
                    .iter()
                    .map(|script| &script.body)
                    .collect::<Vec<_>>()
            );
            let text2 = Printer::new(&parsed.defs, &parsed.names)
                .with_transform_metadata(&parsed.transform_anchors, &parsed.transform_scripts)
                .with_ffi_metadata(&parsed.ffi_preludes, &parsed.ffi_imports)
                .with_bounds(&parsed.generic_bounds)
                .with_traits(&parsed.traits, &parsed.impls)
                .with_lang(&parsed.lang)
                .program(
                    &parsed.funcs,
                    &parsed.strings,
                    &parsed.records,
                    &parsed.trampolines,
                );
            assert_eq!(
                text, text2,
                "round-trip mismatch\n=== printed ===\n{text}\n=== reparsed ===\n{text2}"
            );
        });
    }

    /// The lossless form: print WITH the source cache (file table + spans),
    /// parse back, re-print against a cache rebuilt from the dump's own file
    /// table, and assert text equality — so files, item locations, node
    /// spans, and `let`-name spans all survive the trip.
    fn roundtrip_with_locations(source: &str) {
        use reussir_syntax::source::SourceCache;
        with_tcx(|tcx| {
            let interner = std::sync::Arc::new(reussir_syntax::new_threaded_interner());
            let parse = reussir_syntax::parse_with_interner(source, interner.clone());
            assert!(parse.ok(), "parse errors: {:#?}", parse.errors);
            let prog = surface::program(&parse.root);
            let elab = elaborate(tcx, &prog, &interner);
            assert!(!elab.has_errors(), "elab errors: {:#?}", elab.reports);

            let cache = SourceCache::single("<test>", source);
            let strings = elab.strings.entries();
            let bounds = elab.bound_names();
            let text = Printer::with_sources(&elab.defs, elab.resolver, &cache)
                .with_transform_metadata(&elab.transform_anchors, &elab.transform_scripts)
                .with_ffi_metadata(&elab.ffi_preludes, &elab.ffi_imports)
                .with_bounds(&bounds)
                .program(&elab.elaborated, &strings, &elab.records, &elab.trampolines);
            assert!(
                text.contains("0 = \"<test>\";"),
                "file table missing:\n{text}"
            );
            assert!(text.contains(" in 0"), "item location missing:\n{text}");
            let parsed = parse_program(tcx, &text).expect("re-parse");
            assert_eq!(parsed.files, vec!["<test>".to_string()]);
            assert_eq!(parsed.transform_anchors.len(), elab.transform_anchors.len());
            assert_eq!(
                parsed
                    .transform_scripts
                    .iter()
                    .map(|script| (&script.body, script.file, script.span))
                    .collect::<Vec<_>>(),
                elab.transform_scripts
                    .iter()
                    .map(|script| (&script.body, script.file, script.span))
                    .collect::<Vec<_>>()
            );
            let tramp_locs = |ts: &[crate::semi::ctxt::TrampolineRoot<'_>]| {
                ts.iter()
                    .map(|t| (t.name.clone(), t.file, t.span))
                    .collect::<Vec<_>>()
            };
            assert_eq!(
                tramp_locs(&parsed.trampolines),
                tramp_locs(&elab.trampolines)
            );
            // Rebuild the render cache exactly as a driver would from the table.
            let mut cache2 = SourceCache::new();
            for name in &parsed.files {
                cache2.add_unavailable(name);
            }
            let text2 = Printer::with_sources(&parsed.defs, &parsed.names, &cache2)
                .with_transform_metadata(&parsed.transform_anchors, &parsed.transform_scripts)
                .with_ffi_metadata(&parsed.ffi_preludes, &parsed.ffi_imports)
                .with_bounds(&parsed.generic_bounds)
                .program(
                    &parsed.funcs,
                    &parsed.strings,
                    &parsed.records,
                    &parsed.trampolines,
                );
            assert_eq!(
                text, text2,
                "lossless round-trip mismatch\n=== printed ===\n{text}\n=== reparsed ===\n{text2}"
            );
        });
    }

    #[test]
    fn rejects_unknown_array_and_tensor_operations() {
        with_tcx(|tcx| {
            for op in ["array#unknown", "tensor#unknown"] {
                let text = format!("fn #bad() -> i32 {{ {op}() : i32 }}");
                let error = parse_program(tcx, &text).err();
                assert!(error.is_some_and(|e| e.contains("operation unknown")));
            }
        });
    }

    #[test]
    fn rejects_references_out_of_the_tables() {
        let changes: [(fn(&mut raw::Program), &str); 7] = [
            (|raw| raw.tables.names.clear(), "name 0 is not in the table"),
            (|raw| raw.tables.paths.clear(), "path 0 is not in the table"),
            (
                |raw| raw.tables.strings.clear(),
                "string literal 0 is not in the table",
            ),
            (|raw| raw.tables.tys.clear(), "type 1 is not in the table"),
            // `Cell<..>` contains itself.
            (
                |raw| raw.tables.tys[0] = raw.tables.tys[1].clone(),
                "type 0 is not in the table or comes after its use",
            ),
            (|raw| raw.funcs[0].generics.clear(), "type parameter 0"),
            (|raw| raw.bodies.clear(), "body 0 is not in the file"),
        ];
        with_tcx(|tcx| {
            let [a, b, c, d] = StringToken::from_text("text").words();
            let token = format!("str#{a}#{b}#{c}#{d}");
            let func = format!("fn #f<$3 (T)>(v0 (x): Cell<$3>) -> str {{ {token} : str }}");
            assert!(parse_raw(&func).is_err_and(|e| e.contains("has no payload")));
            let raw = parse_raw(&format!("{token} = \"text\"; {func}")).expect("parse");
            assert!(build_program(tcx, &raw).is_ok());
            for (change, expected) in changes {
                let mut raw = raw.clone();
                change(&mut raw);
                let error = build_program(tcx, &raw).err().expect("incomplete tables");
                assert!(error.contains(expected), "{error}");
            }
        });
    }

    /// The two functions use one entry of the type table.
    #[test]
    fn a_type_parameter_belongs_to_its_item() {
        let text = "\
fn #first<$3 (T)>(v0 (x): Cell<$3>) -> $3;
fn #second<$8 (T)>(v0 (x): Cell<$8>) -> $8;
trait #Map<$4 (Self)> { fn map<$5 (A)>($4, $5) -> Cell<$5>; fn other<$6 (B)>($4, $6) -> Cell<$6>; }";
        with_tcx(|tcx| {
            let raw = parse_raw(text).expect("parse");
            assert_eq!(raw.tables.tys.len(), 4);
            let program = build_program(tcx, &raw).expect("build");
            let generic = |id| tcx.mk_generic(GenericId(id));
            let cell = |id| tcx.mk_cell(generic(id), CellKind::Plain);
            for (method, id) in program.traits[0].methods.iter().zip([1, 2]) {
                assert_eq!(method.params, [generic(0), generic(id)]);
                assert_eq!(method.ret, cell(id));
            }
            for (func, id) in program.funcs.iter().zip([3, 4]) {
                assert_eq!((func.params[0].2, func.return_ty), (cell(id), generic(id)));
            }
        });
        for text in ["fn #f() -> $3;", "fn #f<$3 (T)>() -> $3; fn #g() -> $3;"] {
            assert!(parse_raw(text).is_err(), "{text}");
        }
    }

    #[test]
    fn rejects_malformed_tuple_annotations() {
        for (value, ty) in [
            ("(1 : i32, true : bool)", "(i32,)"),
            ("(1 : i32, true : bool)", "(bool, i32)"),
            ("(1 : i32,)", "i32"),
        ] {
            with_tcx(|tcx| {
                let input = format!("fn #bad() -> {ty} {{ {value} : {ty} }}");
                let error = match parse_program(tcx, &input) {
                    Ok(_) => panic!("accepted {input}"),
                    Err(error) => error,
                };
                assert!(error.contains("tuple expression fields"), "{error}");
            });
        }
    }

    #[test]
    fn roundtrips_keyword_path_segments() {
        // Source names that spell IR keywords print bare in paths.
        roundtrip(
            r#"
            pub struct S { x: i64 }
            pub trait Run { fn apply(self: Self) -> i64; }
            impl Run for S { fn apply(self: Self) -> i64 { self.x } }
            impl S {
                pub fn value(self: Self) -> i64 { self.apply() }
            }
            pub fn proj(s: S) -> i64 { s.value() }
            pub fn record(s: S) -> i64 { proj(s) }
            "#,
        );
    }

    #[test]
    fn items_of_other_packages_stay_without_a_location() {
        use reussir_syntax::source::SourceCache;
        let text = "0 = \"<test>\";\n\n\
                    pub [value] struct #S in 0 [0..9] { \"x\": i64 };\n\n\
                    pub [value] struct #dep::T { \"x\": i64 };\n";
        with_tcx(|tcx| {
            let parsed = parse_program(tcx, text).expect("parse");
            let cache = SourceCache::single("<test>", "");
            let reprinted = Printer::with_sources(&parsed.defs, &parsed.names, &cache).program(
                &parsed.funcs,
                &parsed.strings,
                &parsed.records,
                &parsed.trampolines,
            );
            assert_eq!(reprinted.trim_end(), text.trim_end());
        });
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
            let input = "fn #sign(v0 (i): Int) -> Nat { match v0 : Int { switch scrut { \
             0 => { => 0 : Nat } \
             1.. => { v1=scrut.0.0 => v1 : Nat } \
             ..-1 => { v2=scrut.0 => v2 : Nat } \
             _ => { unreachable } } } : Nat }";
            let p = parse_program(tcx, input).expect("parse range arms");
            let printed = Printer::new(&p.defs, &p.names).program(
                &p.funcs,
                &p.strings,
                &p.records,
                &p.trampolines,
            );
            for arm in ["0 => {", "1.. => {", "..-1 => {", "_ => {"] {
                assert!(printed.contains(arm), "{printed}");
            }
            assert!(printed.find("1..") < printed.find("..-1"), "{printed}");
        });
    }

    #[test]
    fn roundtrips_bigint_types() {
        with_tcx(|tcx| {
            let input = "fn #widen(v0 (n): Nat) -> Int { 5 : Int }";
            let p = parse_program(tcx, input).expect("parse built-in integer types");
            let printed = Printer::new(&p.defs, &p.names).program(
                &p.funcs,
                &p.strings,
                &p.records,
                &p.trampolines,
            );
            assert!(printed.contains("(n): Nat) -> Int {"), "{printed}");
            assert!(printed.contains("5 : Int"), "{printed}");
        });
    }

    #[test]
    fn roundtrips_const_seq_literals() {
        for (ty, value) in [
            ("ConstSeq<i64>", "ConstSeq[1, -2, 9223372036854775807]"),
            ("ConstSeq<f32>", "ConstSeq[1.5, -0.25]"),
            ("ConstSeq<char>", "ConstSeq[char#97]"),
            ("ConstSeq<bool>", "ConstSeq[]"),
            (
                "ConstSeq<ConstSeq<i64>>",
                "ConstSeq[ConstSeq[1, -2] : ConstSeq<i64>, ConstSeq[] : ConstSeq<i64>]",
            ),
        ] {
            with_tcx(|tcx| {
                let input = format!("fn #seq() -> {ty} {{ {value} : {ty} }}");
                let p = parse_program(tcx, &input).expect("parse const_seq literal");
                let printed = Printer::new(&p.defs, &p.names).program(
                    &p.funcs,
                    &p.strings,
                    &p.records,
                    &p.trampolines,
                );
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
                let input = format!("fn #identity(v0 (x): {ty}) -> {ty} {{ v0 : {ty} }}");
                let p = parse_program(tcx, &input).expect("parse tensor type");
                let printed = Printer::new(&p.defs, &p.names).program(
                    &p.funcs,
                    &p.strings,
                    &p.records,
                    &p.trampolines,
                );
                assert!(printed.contains(ty), "{printed}");
                let p = parse_program(tcx, &printed).expect("reparse tensor type");
                let reprinted = Printer::new(&p.defs, &p.names).program(
                    &p.funcs,
                    &p.strings,
                    &p.records,
                    &p.trampolines,
                );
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
                    format!("fn #bad(v0 (x): Tensor<[f32; {dimension}]>) -> () {{ () : () }}");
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
            "import core::intrinsic::tensor; pub fn inspect<T>(x: [T; 4]) -> u64 { let t: Tensor<[T; 4]> = tensor::of(x); tensor::dim(t, 0) }",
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

            let mut cache = SourceCache::new();
            cache.add_virtual(file_name, source);
            let strings = elab.strings.entries();
            let text = Printer::with_sources(&elab.defs, elab.resolver, &cache).program(
                &elab.elaborated,
                &strings,
                &elab.records,
                &elab.trampolines,
            );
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
            "pub struct Pair { a: i64, b: i64 }\n\
             pub fn f(n: i64) -> i64 { let p = Pair { a: n, b: 1 }; p.a + p.b }\n\
             extern \"C\" trampoline \"f_ffi\" = f;",
        );
    }

    #[test]
    fn locations_survive_for_control_flow_and_matches() {
        roundtrip_with_locations(
            "pub enum Opt { None, Some(i64) }\n\
             pub fn g(o: Opt) -> i64 { match o { Opt::None => 0, Opt::Some(x) => { let y = x; y } } }",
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
    fn roundtrips_device_arrays_and_placement_markers() {
        roundtrip(
            r#"
            #[placement(devices = "3", memory_kind = "device", layout = "auto")]
            pub struct [value] P {}
            pub struct [value] Holder<T, P> { value: DevArray<T, P> }
            pub fn id<T, P>(x: DevArray<T, P>) -> DevArray<T, P> { x }
            pub fn default(x: DevArray<f32>) -> DevArray<f32> { id_default(x) }
            fn id_default<T, P>(x: DevArray<T, P>) -> DevArray<T, P> { x }
            pub fn marker(x: DefaultPlacement) -> DefaultPlacement { x }
            pub fn scalar(x: DevArray<f32, P>) -> DevArray<f32, P> { id(x) }
            pub fn shaped(x: DevArray<[u32; ?, 0, 65536]>) -> DevArray<[u32; ?, 0, 65536]> { x }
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
        // The three FFI item forms: a foreign prelude, an opaque record, and
        // foreign-bodied imports (with an escape-y body to exercise quoting).
        roundtrip(
            r#"
            extern "rust" [{ use reussir_rt::collections::vec::Vec as RVec; }];

            #[ffi(rust = "::reussir_rt::collections::vec::Vec")]
            pub struct Vec<T>;

            #[ffi(import)]
            pub fn new<T>() -> Vec<T> [{ RVec::new() }];

            #[ffi(import)]
            pub fn push<T>(v: Vec<T>, x: T) -> Vec<T> [{ RVec::push(v, "\"".len() as i64; x) }];

            pub fn use_it() -> Vec<f64> { push(new<f64>(), 1.0) }
            "#,
        );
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
            pub fn use_arc(a: Arc<Data>) -> Arc<Data> {
                a
            }
            pub fn maybe(a: Nullable<Arc<Data>>) -> Nullable<Arc<Data>> {
                a
            }
            pub fn generic<T>(a: Arc<T>) -> Arc<T> {
                a
            }
            pub fn make(v: i64) -> Arc<Data> {
                Arc<Data> { value: v }
            }
            pub fn make_some() -> Arc<Opt<i64>> {
                Arc<Opt<i64>>::Some(1)
            }
            pub fn make_none() -> Arc<Opt<i64>> {
                Arc<Opt<i64>>::None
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
    fn roundtrips_math_intrinsics() {
        roundtrip(
            "fn f(x: f64) -> bool { \
             core::intrinsic::math::isnan(core::intrinsic::math::fma(x, x, x, 127), 0) }",
        );
        roundtrip_with_locations(
            "pub fn g(x: f64) -> f64 { core::intrinsic::math::fpowi(x, 3, 1) }",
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
    fn roundtrips_inline_modes() {
        roundtrip_with_locations(
            "#[inline] pub fn next(inline: i32) -> i32 { inline + 1 }\n\
             #[inline(substitution)] pub fn last(substitution: i32) -> i32 { substitution - 1 }\n\
             #[kernel] #[inline(substitution)] pub fn same(x: i32) -> i32 { x }",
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
    fn roundtrips_quoted_names() {
        roundtrip(
            "pub struct [value] S { cafe\u{301}: i64 } \
             pub enum E { V { cafe\u{301}: i64 }, W } \
             pub fn f(s: S) -> i64 { s.cafe\u{301} } \
             extern \"C\" trampoline \"a\\\"b\" = f;",
        );
    }

    #[test]
    fn roundtrips_a_polymorphic_function() {
        roundtrip("fn id<T>(x: T) -> T { x } pub fn use_it(n: i32) -> i32 { id(n) }");
    }

    #[test]
    fn roundtrips_scalar_control_flow() {
        roundtrip(
            "pub fn fib(n: u64) -> u64 { \
             let m = n + 1; \
             if n <= 1 { m } else { fib(n - 1) + fib(n - 2) } }",
        );
    }

    #[test]
    fn roundtrips_if_without_else() {
        roundtrip("pub fn noop() { } pub fn tick(n: u64) { if n > 1 { noop() } }");
    }

    /// The sugar is pure syntax: an omitted `else` elaborates to exactly the
    /// HIR of an explicit empty `else {}`.
    #[test]
    fn if_without_else_matches_explicit_empty_else() {
        fn printed_hir(source: &str) -> String {
            with_tcx(|tcx| {
                let interner = std::sync::Arc::new(reussir_syntax::new_threaded_interner());
                let parse = reussir_syntax::parse_with_interner(source, interner.clone());
                assert!(parse.ok(), "parse errors: {:#?}", parse.errors);
                let prog = surface::program(&parse.root);
                let elab = elaborate(tcx, &prog, &interner);
                assert!(!elab.has_errors(), "elab errors: {:#?}", elab.reports);
                let strings = elab.strings.entries();
                Printer::new(&elab.defs, elab.resolver).program(
                    &elab.elaborated,
                    &strings,
                    &elab.records,
                    &elab.trampolines,
                )
            })
        }

        let sugar = printed_hir("pub fn noop() { } pub fn tick(n: u64) { if n > 1 { noop() } }");
        let explicit =
            printed_hir("pub fn noop() { } pub fn tick(n: u64) { if n > 1 { noop() } else { } }");
        assert_eq!(sugar, explicit);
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
    fn roundtrips_a_match() {
        roundtrip(
            "pub enum Opt { None, Some(i32) } \
             pub fn unwrap(o: Opt) -> i32 { match o { Opt::None => 0, Opt::Some(x) => x } }",
        );
    }

    /// Record visibility survives the textual trip: `pub` prints on the
    /// record head and parses back to `Public`; an unmarked record stays
    /// `Private`. The marker is what lets a package interface (`--emit rri`)
    /// distinguish nameable surface records from private ones shipped only
    /// for layout.
    #[test]
    fn record_visibility_roundtrips() {
        use reussir_syntax::kind::Resolver as _;
        with_tcx(|tcx| {
            let source = "pub struct Data { value: i64 } \
                          struct Hidden { value: i64 } \
                          pub fn get(d: Data) -> i64 { d.value } \
                          fn peek(h: Hidden) -> i64 { h.value }";
            let interner = std::sync::Arc::new(reussir_syntax::new_threaded_interner());
            let parse = reussir_syntax::parse_with_interner(source, interner.clone());
            assert!(parse.ok(), "parse errors: {:#?}", parse.errors);
            let prog = surface::program(&parse.root);
            let elab = elaborate(tcx, &prog, &interner);
            assert!(!elab.has_errors(), "elab errors: {:#?}", elab.reports);

            let strings = elab.strings.entries();
            let text = Printer::new(&elab.defs, elab.resolver).program(
                &elab.elaborated,
                &strings,
                &elab.records,
                &elab.trampolines,
            );
            assert!(text.contains("pub [shared] struct #Data"), "{text}");
            assert!(text.contains("\n[shared] struct #Hidden"), "{text}");

            let parsed = parse_program(tcx, &text).expect("re-parse");
            let vis_of = |name: &str| {
                parsed
                    .records
                    .values()
                    .find(|r| parsed.names.resolve(r.name) == name)
                    .expect("record present")
                    .visibility
            };
            assert_eq!(vis_of("Data"), surface::Visibility::Public);
            assert_eq!(vis_of("Hidden"), surface::Visibility::Private);
        });
        roundtrip(
            "pub struct Data { value: i64 } \
             struct Hidden { value: i64 } \
             pub fn get(d: Data) -> i64 { d.value } \
             fn peek(h: Hidden) -> i64 { h.value }",
        );
    }

    #[test]
    fn roundtrips_a_nullable_match() {
        roundtrip(
            r#"
            pub struct RcBox<T> { value: T }

            pub fn unwrap_or(n: Nullable<RcBox<i32>>, d: i32) -> i32 {
                match n {
                    Nullable::NonNull(b) => b.value,
                    Nullable::Null => d
                }
            }
            "#,
        );
    }

    #[test]
    fn roundtrips_nested_scrutinee_paths() {
        // A nested pattern produces depth-2 scrutinee paths (`scrut.1.0`),
        // whose adjacent indices lex as one float-shaped token — the grammar
        // must split it back (regression: this used to fail to re-parse).
        roundtrip(
            "pub enum L { C(i32, L), N } \
             pub fn two(l: L) -> i32 { \
             match l { L::C(x, L::C(y, N)) => x + y, L::C(x, t) => x, L::N => 0 } }",
        );
    }

    #[test]
    fn roundtrips_extreme_and_radix_literals() {
        // Arbitrary-precision literals survive the text round trip at full
        // width; radix forms normalize to decimal; floats stay exact decimals.
        roundtrip(
            "pub fn big() -> u64 { 18446744073709551615 } \
             pub fn hex() -> u32 { 0xDEAD_BEEF } \
             pub fn neg() -> i64 { -9223372036854775808 } \
             pub fn tenth() -> f64 { 0.1 } \
             pub fn tiny() -> f64 { 2.5e-300 }",
        );
    }

    #[test]
    fn roundtrips_regional_generics() {
        // A generic `[flex]`-bound function (so `regional_generics` is non-empty)
        // and a turbofished regional call.
        roundtrip(
            "pub struct [regional] TestCell<T> { v: T, next: [field] TestCell<T> } \
             regional fn foo<T>(bar: [flex] T) -> i32 { 0 } \
             regional fn use_ok(c: [flex] TestCell<i32>) -> i32 { foo(c) }",
        );
    }

    #[test]
    fn lang_markers_roundtrip() {
        roundtrip(
            r#"
            #[lang("partial_eq")]
            pub trait PartialEq { fn eq(self: Self, other: Self) -> bool; }
            #[lang("ordering")]
            pub enum Ordering { Less(), Equal(), Greater() }
            #[sealed]
            pub trait Machine { }
            #[lang("ptr_like")]
            #[sealed]
            pub trait Pointerish { }
            "#,
        );
    }

    #[test]
    fn trait_items_roundtrip() {
        // Declarations exercise every serialized facet: supertraits, method
        // generics with bounds, all three receiver forms (value / Arc /
        // [flex]), regional methods, bounded impl generics, and both ground
        // and generic impls.
        roundtrip(
            "pub trait Show { fn show(self: Self) -> i64; }\n\
             pub trait Fancy : Show {\n\
                 fn fancy<U: Num>(self: Self, u: U) -> i64;\n\
             }\n\
             pub trait Shared { fn get(self: Arc<Self>) -> i64; }\n\
             pub trait Ticker { regional fn tick(self: [flex] Self) -> unit; }\n\
             pub struct P { pub x: i64 }\n\
             pub struct Box<T> { pub v: T }\n\
             impl Show for P { fn show(self: Self) -> i64 { self.x } }\n\
             impl<T: Num> Show for Box<T> { fn show(self: Self) -> i64 { 1 } }",
        );
    }

    #[test]
    fn the_generic_environment_has_the_names_of_method_generics() {
        use reussir_syntax::kind::Resolver;
        with_tcx(|tcx| {
            let text = "trait #Show<$0 (Self)> { fn show<$1 (U)>($0, $1) -> i64; }";
            let mut parsed = parse_program(tcx, text).expect("parse");
            let traits = parsed.rebuild_traits(tcx);
            let env = parsed.rebuild_generic_env(&traits);
            let names = env.iter().map(|info| parsed.names.resolve(info.name));
            assert_eq!(names.collect::<Vec<_>>(), ["Self", "U"]);
        });
    }

    #[test]
    fn trait_calls_roundtrip() {
        // Both TraitCall spellings survive: the dot form and the trait path
        // form, in a generic body (ground receivers resolve to plain calls).
        roundtrip(
            "pub trait Show { fn show(self: Self) -> i64; }\n\
             pub struct P { pub x: i64 }\n\
             impl Show for P { fn show(self: Self) -> i64 { self.x } }\n\
             pub fn dot<T: Show>(x: T) -> i64 { x.show() }\n\
             pub fn path<T: Show>(x: T) -> i64 { Show::show(x) }\n\
             pub fn ground(p: P) -> i64 { p.show() }",
        );
    }

    #[test]
    fn sealed_builtins_never_serialize() {
        with_tcx(|tcx| {
            let interner = std::sync::Arc::new(reussir_syntax::new_threaded_interner());
            let source = "pub trait Show { fn show(self: Self) -> i64; }";
            let parse = reussir_syntax::parse_with_interner(source, interner.clone());
            assert!(parse.ok());
            let prog = surface::program(&parse.root);
            let elab = elaborate(tcx, &prog, &interner);
            assert!(!elab.has_errors(), "{:#?}", elab.reports);
            let (traits, impls) =
                crate::semi::hir::trait_texts(&elab.traits, &elab.defs, elab.resolver);
            let strings = elab.strings.entries();
            let text = Printer::new(&elab.defs, elab.resolver)
                .with_traits(&traits, &impls)
                .program(&elab.elaborated, &strings, &elab.records, &elab.trampolines);
            assert!(text.contains("trait #Show"), "{text}");
            for builtin in [
                "Num",
                "Integral",
                "FloatingPoint",
                "PtrLike",
                "Sync",
                "AddrSpace",
            ] {
                assert!(
                    !text.contains(&format!("trait #{builtin}")),
                    "sealed `{builtin}` must not serialize:\n{text}"
                );
            }
        });
    }

    #[test]
    fn bounded_generics_roundtrip() {
        let source = "struct M<T : Num> { v: T }\n\
                      fn f<T : Integral + Sync>(x: T) -> T { x }\n\
                      fn g<T>(x: T) -> T { x }";
        with_tcx(|tcx| {
            let interner = std::sync::Arc::new(reussir_syntax::new_threaded_interner());
            let parse = reussir_syntax::parse_with_interner(source, interner.clone());
            assert!(parse.ok(), "parse errors: {:#?}", parse.errors);
            let prog = surface::program(&parse.root);
            let elab = elaborate(tcx, &prog, &interner);
            assert!(!elab.has_errors(), "elab errors: {:#?}", elab.reports);

            let strings = elab.strings.entries();
            let bounds = elab.bound_names();
            let text = Printer::new(&elab.defs, elab.resolver)
                .with_bounds(&bounds)
                .program(&elab.elaborated, &strings, &elab.records, &elab.trampolines);
            assert!(text.contains("struct #M<$0 (T): Num>"), "{text}");
            assert!(text.contains(": Integral + Sync>"), "{text}");
            // The unbounded generic prints bare.
            assert!(text.contains("fn #g<$0 (T)>"), "{text}");

            let parsed = parse_program(tcx, &text).expect("re-parse");
            let trait_bound = |name: &str| {
                crate::semi::hir::Bound::Trait(crate::semi::hir::BoundPath {
                    segments: vec![name.to_string()],
                })
            };
            let mut entries: Vec<(u32, Vec<crate::semi::hir::Bound>)> = parsed
                .generic_bounds
                .iter()
                .map(|(g, bs)| (g.0, bs.clone()))
                .collect();
            entries.sort_by_key(|(g, _)| *g);
            assert_eq!(
                entries,
                [
                    (0, vec![trait_bound("Num")]),
                    (1, vec![trait_bound("Integral"), trait_bound("Sync")]),
                ]
            );
        });
        // And byte-stability through both round-trip forms.
        roundtrip(source);
        roundtrip_with_locations(source);
    }

    /// A pre-bounds dump (bound-less binder) still parses, with empty bounds.
    #[test]
    fn boundless_binder_still_parses() {
        with_tcx(|tcx| {
            let text = "fn #id<$0 (T)>(v0 (x): $0) -> $0 {\n    v0 : $0\n}\n";
            let parsed = parse_program(tcx, text).expect("parse");
            assert!(parsed.generic_bounds.is_empty());
            assert_eq!(parsed.funcs.len(), 1);
        });
    }

    /// A method is a plain function under the type-suffixed path with a
    /// `self`-named first parameter; both round-trip forms hold.
    #[test]
    fn roundtrip_method_function() {
        let source = "pub struct Point { pub x: i64, y: i64 }\n\
                      impl Point {\n\
                          pub fn area(self: Self) -> i64 { self.x * self.y }\n\
                      }\n\
                      fn use_it(p: Point) -> i64 { p.area() }";
        roundtrip(source);
        roundtrip_with_locations(source);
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
    fn roundtrips_field_visibility() {
        with_tcx(|tcx| {
            let source = "pub struct [value] S { pub x: i64, y: i64 }\n\
                          pub struct T(pub i64, i64);\n\
                          pub struct [regional] R { pub c: [field] R, d: i64 }";
            let interner = std::sync::Arc::new(reussir_syntax::new_threaded_interner());
            let parse = reussir_syntax::parse_with_interner(source, interner.clone());
            assert!(parse.ok(), "parse errors: {:#?}", parse.errors);
            let prog = surface::program(&parse.root);
            let elab = elaborate(tcx, &prog, &interner);
            assert!(!elab.has_errors(), "elab errors: {:#?}", elab.reports);

            let strings = elab.strings.entries();
            let text = Printer::new(&elab.defs, elab.resolver).program(
                &elab.elaborated,
                &strings,
                &elab.records,
                &elab.trampolines,
            );
            // `pub` precedes the name, and the `field` marker; a private
            // member carries no marker.
            assert!(
                text.contains("pub [value] struct #S { pub \"x\": i64, \"y\": i64 };"),
                "{text}"
            );
            assert!(
                text.contains("pub [shared] struct #T(pub i64, i64);"),
                "{text}"
            );
            assert!(text.contains("pub \"c\": field "), "{text}");
        });
        // And the marker survives print -> parse -> print byte-identically.
        roundtrip(
            "pub struct [value] S { pub x: i64, y: i64 }\n\
             pub struct T(pub i64, i64);\n\
             pub struct [regional] R { pub c: [field] R, d: i64 }",
        );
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
                "pub fn #f() -> i64 { while [v0 = 0 : i64] (0 : i64) { 0 : i64 } : i64 }",
                "pub fn #f() -> i64 { while [v0 = 0 : i64] (true : bool) { true : bool } : i64 }",
                "pub fn #f() -> bool { while [v0 = 0 : i64] (true : bool) { 0 : i64 } : bool }",
            ] {
                assert!(
                    parse_program(tcx, text).is_err(),
                    "accepted malformed while: {text}"
                );
            }
        });
    }
}
