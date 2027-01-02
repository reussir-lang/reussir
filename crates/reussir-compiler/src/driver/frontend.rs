//! The front leg: parse, elaborate, and monomorphize an input — a source
//! file, a whole package, or a textual `.hir`/`.mir` re-entry — stopping at
//! whichever stage `--emit` requests: a text dump (HIR, the `.rri`
//! interface, MIR) or the lowered module(s) handed to the back leg.

use std::path::Path;

use reussir_backend::melior::{Context, ir::Module};
use reussir_codegen::lower::{CodegenUnit, LinkagePolicy, LoweringError, Sanitizer, lower_unit};
use reussir_codegen::source::{FileId, SourceCache};
use reussir_core::feature::FeatureSet;
use reussir_core::full::interface;
use reussir_core::full::mir;
use reussir_core::full::mono::{MonoInput, MonoTraits, monomorphize};
use reussir_core::semi::hir;
use reussir_core::semi::resolve::DefTable;
use reussir_core::semi::ty::TyCtxt;
use reussir_core::semi::{Elaborator, Report, render_reports_to};
use reussir_core::surface;
use reussir_syntax::diagnostics;
use reussir_syntax::kind::{Resolver, TokenKey};
use rustc_hash::FxHashSet;

use crate::{ir_file, package};

use super::Produced;
use super::cli::{Cli, Input, resolve_drop_order};
use super::stage::Stage;

/// The optional features this build includes, and so can lower.
fn build_features() -> FeatureSet {
    FeatureSet::from_fn(|feature| reussir_backend::features::enabled(feature.name()))
}

/// The optional features the program may use: those this build includes, or
/// every feature when compiling a built-in package, which declares items for
/// all of them; what this build cannot lower stays unlowered.
fn program_features(cli: &Cli) -> FeatureSet {
    if cli.builtin {
        FeatureSet::all()
    } else {
        build_features()
    }
}

/// Render middle-end reports with the driver's explicit color policy.
fn render_reports(cli: &Cli, cache: &SourceCache, reports: &[Report]) -> bool {
    render_reports_to(cache, reports, cli.use_color(), std::io::stderr().lock())
}

/// The arena-scoped front leg for package mode: elaborate every discovered
/// file as one translation unit, then continue exactly as the single-file
/// source path does.
///
/// An empty `Err` string signals diagnostics were already printed (a compile
/// failure, exit 1) rather than a driver error (exit 2).
pub(crate) fn frontend_package<'c, 'tcx>(
    context: &'c reussir_backend::melior::Context,
    tcx: &TyCtxt<'tcx>,
    target: Stage,
    pkg: &mut package::PackageSource,
    pkg_name: &str,
    interner: &std::sync::Arc<reussir_syntax::MultiThreadedTokenInterner>,
    cli: &Cli,
) -> Result<Produced<'c>, String> {
    use reussir_core::semi::{ExternPackage, PackageFile, elaborate_package_with_externs};

    // Dependency interfaces load and gate first — their tables must exist
    // before any consumer resolution runs.
    let extern_specs = crate::externs::join_specs(&cli.externs, &cli.extern_srcs)?;
    let extern_files = elsa::FrozenVec::new();
    let externs = crate::externs::load(&extern_specs, Some(pkg_name), &extern_files)?;

    // Extern sources join the consumer's cache only when the pipeline runs
    // into monomorphization: that is where reports and debug locations can
    // land inside imported bodies. The text-dump targets (`hir`, `rri`) print
    // the consumer's file table verbatim, so growing the cache there would
    // leak consumer-anchored dependency paths into the artifact (breaking the
    // rri's byte-stability across checkouts).
    let extern_files: Vec<Vec<FileId>> = if target > Stage::Rri {
        externs
            .iter()
            .map(|ext| ext.register_sources(&mut pkg.cache))
            .collect()
    } else {
        externs.iter().map(|_| Vec::new()).collect()
    };
    let pkg: &package::PackageSource = pkg;

    let name = pkg.cache.name(FileId::ROOT);
    let programs: Vec<surface::Program> = pkg
        .files
        .iter()
        .map(|f| surface::program(&f.parse.root))
        .collect();
    let mut keys = interner.clone();
    let files: Vec<PackageFile> = pkg
        .files
        .iter()
        .zip(&programs)
        .map(|(f, program)| PackageFile {
            file: f.file,
            module: f
                .module
                .iter()
                .map(|seg| reussir_syntax::Interner::get_or_intern(&mut keys, seg))
                .collect(),
            program,
        })
        .collect();
    let extern_pkgs: Vec<ExternPackage<'_>> = externs
        .iter()
        .zip(&extern_files)
        .map(|(ext, files)| ExternPackage {
            name: ext.name,
            interface: &ext.interface,
            files,
        })
        .collect();
    let mut elab =
        elaborate_package_with_externs(tcx, &files, interner, &extern_pkgs, program_features(cli));
    elab.lowered_features = build_features();
    if render_reports(cli, &pkg.cache, &elab.reports) {
        return Err(String::new());
    }
    if target == Stage::Hir {
        // The dump has all traits and impls of the dependencies. This makes those
        // that the package did not use.
        let (traits, impls) = hir::trait_texts(&elab.traits, &elab.defs, elab.resolver);
        elab.report_extern_errors();
        if render_reports(cli, &pkg.cache, &elab.reports) {
            return Err(String::new());
        }
        let bounds = elab.bound_names();
        let printer = if cli.no_source_locations {
            hir::print::Printer::new(&elab.defs, elab.resolver)
        } else {
            hir::print::Printer::with_sources(&elab.defs, elab.resolver, &pkg.cache)
        }
        .with_transform_metadata(&elab.transform_anchors, &elab.transform_scripts)
        .with_ffi_metadata(&elab.ffi_preludes, &elab.ffi_imports)
        .with_bounds(&bounds)
        .with_drop_order(Some(resolve_drop_order(cli, None)?));
        let lang = elab.lang.declared_by_def();
        let printer = printer.with_traits(&traits, &impls).with_lang(&lang);
        let strings = elab.strings.entries();
        let text = printer.program(&elab.elaborated, &strings, &elab.records, &elab.trampolines);
        return Ok(Produced::Text(text));
    }
    if target == Stage::Rri {
        let closure = interface::export_closure(&elab.mono_input());
        // The ancillary tables travel only as far as the closure reaches:
        // strings the shipped bodies reference, ffi textures of shipped
        // functions (with the preludes of their files), transform scripts
        // only when a shipped body is anchored. Trampolines never ship —
        // they are this package's own link surface and mono roots.
        let strings: Vec<_> = elab
            .strings
            .entries()
            .into_iter()
            .filter(|(token, _)| closure.strings.contains(token))
            .collect();
        let ffi_imports: rustc_hash::FxHashMap<_, _> = elab
            .ffi_imports
            .iter()
            .filter(|(def, _)| closure.bodies.contains(def))
            .map(|(def, import)| (*def, import.clone()))
            .collect();
        let ffi_files: rustc_hash::FxHashSet<FileId> =
            ffi_imports.values().map(|import| import.file).collect();
        let ffi_preludes: Vec<_> = elab
            .ffi_preludes
            .iter()
            .filter(|prelude| ffi_files.contains(&prelude.file))
            .cloned()
            .collect();
        let anchors: Vec<_> = elab
            .transform_anchors
            .iter()
            .copied()
            .filter(|def| closure.bodies.contains(def))
            .collect();
        let scripts: Vec<_> = if anchors.is_empty() {
            Vec::new()
        } else {
            elab.transform_scripts.clone()
        };
        // The source cache stores canonical paths (package discovery dedups
        // through them), so the root must be canonicalized the same way for
        // the prefix strip to hold.
        let file_root = match (&cli.package_root, &cli.input) {
            (Some(root), _) => Some(root.clone()),
            (None, Some(input)) => input.parent().map(Path::to_path_buf),
            _ => None,
        }
        .map(|root| root.canonicalize().unwrap_or(root));
        let bounds = elab.bound_names();
        let printer = if cli.no_source_locations {
            hir::print::Printer::new(&elab.defs, elab.resolver)
        } else {
            hir::print::Printer::with_sources(&elab.defs, elab.resolver, &pkg.cache)
        }
        .with_transform_metadata(&anchors, &scripts)
        .with_ffi_metadata(&ffi_preludes, &ffi_imports)
        .with_bounds(&bounds)
        .with_drop_order(Some(resolve_drop_order(cli, None)?))
        .with_interface(hir::print::InterfaceEmit {
            format: interface::RRI_FORMAT,
            package: cli.package_name.as_deref().unwrap_or_default(),
            producer: &ir_file::PRODUCER,
            bodies: &closure.bodies,
            protos: &closure.protos,
            records: &closure.records,
            requirements: &elab.feature_requirements,
            file_root: file_root.as_deref(),
        });
        let (traits, impls) = hir::selected_trait_texts(
            &elab.traits,
            &elab.defs,
            elab.resolver,
            |t| closure.traits.contains(&t.def),
            |i| closure.impls.contains(&i.id),
        );
        let lang = elab.lang.declared_by_def();
        let text = printer
            .with_traits(&traits, &impls)
            .with_lang(&lang)
            .program(&elab.elaborated, &strings, &elab.records, &[]);
        return Ok(Produced::Text(text));
    }
    let (mut full, reports) = monomorphize(&elab.mono_input());
    full.drop_order = Some(resolve_drop_order(cli, None)?);
    if render_reports(cli, &pkg.cache, &reports) {
        return Err(String::new());
    }
    finish_mir(
        context,
        tcx,
        target,
        name,
        Some(&pkg.cache),
        cli,
        &full,
        &elab.defs,
        elab.resolver,
    )
}

/// The arena-scoped front leg for a source/`.hir`/`.mir` input: run the frontend
/// from the entry stage to `target`, yielding a text dump or a lowered module.
///
/// An empty `Err` string signals diagnostics were already printed (a compile
/// failure, exit 1) rather than a driver error (exit 2).
pub(crate) fn frontend<'c, 'tcx>(
    context: &'c reussir_backend::melior::Context,
    tcx: &TyCtxt<'tcx>,
    stage: Stage,
    target: Stage,
    input: &Input,
    cli: &Cli,
) -> Result<Produced<'c>, String> {
    let sources = &input.sources;
    let name = sources.name(FileId::ROOT);
    let source = sources.source(FileId::ROOT);
    match stage {
        Stage::Rr => {
            let interner = std::sync::Arc::new(reussir_syntax::new_threaded_interner());
            let parse = reussir_syntax::parse_with_interner(source, interner.clone());
            if !parse.ok() {
                let _ = diagnostics::render_errors(
                    sources,
                    FileId::ROOT,
                    &parse.errors,
                    cli.use_color(),
                    std::io::stderr().lock(),
                );
                return Err(String::new());
            }
            let prog = surface::program(&parse.root);
            let mut elab = Elaborator::new(tcx, &interner);
            elab.features = program_features(cli);
            elab.lowered_features = build_features();
            elab.run(&prog);
            if render_reports(cli, sources, &elab.reports) {
                return Err(String::new());
            }
            if target == Stage::Hir {
                let bounds = elab.bound_names();
                let printer = if cli.no_source_locations {
                    hir::print::Printer::new(&elab.defs, elab.resolver)
                } else {
                    hir::print::Printer::with_sources(&elab.defs, elab.resolver, sources)
                }
                .with_transform_metadata(&elab.transform_anchors, &elab.transform_scripts)
                .with_ffi_metadata(&elab.ffi_preludes, &elab.ffi_imports)
                .with_bounds(&bounds)
                .with_drop_order(Some(resolve_drop_order(cli, None)?));
                let (traits, impls) = hir::trait_texts(&elab.traits, &elab.defs, elab.resolver);
                let lang = elab.lang.declared_by_def();
                let printer = printer.with_traits(&traits, &impls).with_lang(&lang);
                let strings = elab.strings.entries();
                let text =
                    printer.program(&elab.elaborated, &strings, &elab.records, &elab.trampolines);
                return Ok(Produced::Text(text));
            }
            let (mut full, reports) = monomorphize(&elab.mono_input());
            full.drop_order = Some(resolve_drop_order(cli, None)?);
            if render_reports(cli, sources, &reports) {
                return Err(String::new());
            }
            finish_mir(
                context,
                tcx,
                target,
                name,
                Some(sources),
                cli,
                &full,
                &elab.defs,
                elab.resolver,
            )
        }
        Stage::Hir | Stage::Rri => {
            let mut parsed = ir_file::read_hir(input.content())
                .and_then(|raw| hir::build::build_program(tcx, &raw))
                .map_err(|e| format!("{name}: {e}"))?;
            parsed.drop_order = Some(resolve_drop_order(cli, parsed.drop_order)?);
            // An interface is not a resumable program: its prototypes have no
            // bodies to compile and its mono roots stayed home. Loading one
            // is `--extern`'s job (a later PR), not pipeline re-entry.
            // It can only be printed again, in its text or its binary form.
            match (&parsed.header, stage) {
                (Some(_), Stage::Hir) => {
                    return Err(format!(
                        "{name}: this is a package interface (`.rri`), not a plain HIR \
                         program; an interface describes another package's exports and \
                         cannot re-enter the pipeline"
                    ));
                }
                (None, Stage::Rri) => {
                    return Err(format!(
                        "{name}: this is a plain HIR program, not a package interface"
                    ));
                }
                _ => {}
            }
            // The dump's file table names the original sources. Rebuild the
            // same dense ids, but delay opening paths until diagnostics or
            // debug locations actually need source text. An old, table-less
            // dump has no locations at all.
            let dump_sources = refetch_sources(&parsed.files);
            if target <= Stage::Rri {
                let sources = dump_sources.as_ref().filter(|_| !cli.no_source_locations);
                return Ok(Produced::Text(reprint(&parsed, sources)));
            }
            let trait_db = parsed.rebuild_traits(tcx);
            // The dump's own bound table, resolved against those rebuilt
            // trait identities: bounds steer PolyFFI bridge rendering and the
            // export closure, so dropping them would resume a different
            // program rather than the serialized one.
            let generic_env = parsed.rebuild_generic_env(&trait_db);
            let input = MonoInput {
                drop_order: parsed.drop_order,
                tcx,
                defs: &parsed.defs,
                resolver: &parsed.names,
                elaborated: &parsed.funcs,
                records: &parsed.records,
                trampolines: &parsed.trampolines,
                transform_anchors: &parsed.transform_anchors,
                transform_scripts: &parsed.transform_scripts,
                ffi_imports: &parsed.ffi_imports,
                ffi_preludes: &parsed.ffi_preludes,
                strings: parsed.strings.clone(),
                // A plain `.hir` re-entry is a closed world; interfaces load
                // via `--extern` (package mode) only.
                externs: Default::default(),
                traits: MonoTraits {
                    db: Some(&trait_db),
                    env: Some(&generic_env),
                },
                // The dump's `#[lang]` markers, so re-entered comparison
                // dispatch keeps its intrinsic lowering.
                lang: parsed.lang.clone(),
                features: Default::default(),
            };
            let (full, reports) = monomorphize(&input);
            match &dump_sources {
                Some(cache) => {
                    if render_reports(cli, cache, &reports) {
                        return Err(String::new());
                    }
                }
                None => {
                    if render_reports(cli, sources, &reports) {
                        return Err(String::new());
                    }
                }
            }
            finish_mir(
                context,
                tcx,
                target,
                name,
                dump_sources.as_ref(),
                cli,
                &full,
                &parsed.defs,
                &parsed.names,
            )
        }
        Stage::Mir => {
            let mut parsed = ir_file::read_mir(input.content())
                .and_then(|raw| mir::build::build_program(tcx, &raw))
                .map_err(|e| format!("{name}: {e}"))?;
            parsed.program.drop_order = Some(resolve_drop_order(cli, parsed.program.drop_order)?);
            let dump_sources = refetch_sources(&parsed.files);
            finish_mir(
                context,
                tcx,
                target,
                name,
                dump_sources.as_ref(),
                cli,
                &parsed.program,
                &parsed.defs,
                &parsed.names,
            )
        }
        _ => unreachable!("frontend only handles rr/hir/mir inputs"),
    }
}

/// Print a HIR program or an interface that was read from a file.
fn reprint(parsed: &hir::build::Parsed<'_>, sources: Option<&SourceCache>) -> String {
    let printer = match sources {
        Some(cache) => hir::print::Printer::with_sources(&parsed.defs, &parsed.names, cache),
        None => hir::print::Printer::new(&parsed.defs, &parsed.names),
    }
    .with_transform_metadata(&parsed.transform_anchors, &parsed.transform_scripts)
    .with_ffi_metadata(&parsed.ffi_preludes, &parsed.ffi_imports)
    .with_bounds(&parsed.generic_bounds)
    .with_drop_order(parsed.drop_order)
    .with_traits(&parsed.traits, &parsed.impls)
    .with_lang(&parsed.lang);
    let protos: FxHashSet<_> = parsed
        .funcs
        .iter()
        .filter(|f| f.body.is_none() && !parsed.ffi_imports.contains_key(&f.def))
        .map(|f| f.def)
        .collect();
    let bodies = parsed
        .funcs
        .iter()
        .map(|f| f.def)
        .filter(|def| !protos.contains(def))
        .collect();
    let records = parsed.records.keys().copied().collect();
    let printer = match &parsed.header {
        Some(header) => printer.with_interface(hir::print::InterfaceEmit {
            format: header.format,
            package: &header.package,
            producer: &header.producer,
            bodies: &bodies,
            protos: &protos,
            records: &records,
            requirements: &parsed.requirements,
            file_root: None,
        }),
        None => printer,
    };
    printer.program(
        &parsed.funcs,
        &parsed.strings,
        &parsed.records,
        &parsed.trampolines,
    )
}

/// Rebuild a source cache from an IR dump's file table so its spans keep
/// resolving: real paths are registered for lazy loading, while virtual
/// (`<bracketed>`) entries become name-only placeholders. `None` means the dump
/// was printed without locations.
pub(crate) fn refetch_sources(files: &[String]) -> Option<SourceCache> {
    if files.is_empty() {
        return None;
    }
    let mut cache = SourceCache::new();
    for name in files {
        if name.starts_with('<') {
            cache.add_unavailable(name);
        } else {
            cache.add_lazy_file(name);
        }
    }
    Some(cache)
}

/// Return a lowered value, rendering a source-owned lowering failure through
/// the same ariadne path as parser and elaboration diagnostics. A lowering
/// failure without usable source metadata retains the traditional plain-text
/// driver error.
pub(crate) fn lower_or_render<T>(
    result: std::result::Result<T, LoweringError>,
    sources: Option<&SourceCache>,
    name: &str,
    color: bool,
) -> Result<T, String> {
    match result {
        Ok(value) => Ok(value),
        Err(error) => {
            if let (Some(sources), Some((file, span))) = (sources, error.source_location())
                && file.index() < sources.len()
            {
                let diagnostic = diagnostics::Diagnostic {
                    file,
                    span: span.map(|span| (span.start, span.end)),
                    severity: diagnostics::Severity::Error,
                    message: error.message(),
                    related: &[],
                };
                let _ = diagnostics::render(
                    sources,
                    std::slice::from_ref(&diagnostic),
                    color,
                    std::io::stderr().lock(),
                );
                Err(String::new())
            } else {
                Err(format!("{name}: {error}"))
            }
        }
    }
}

/// A linked program using `Nat` or `Int` needs the rcgmp runtime, which is
/// built for the targets the toolchain carries it for: report its absence
/// before compiling rather than as unresolved symbols at link time.
fn check_rcgmp_runtime(cli: &Cli) -> Result<(), String> {
    // Without runtime directories the link step reports the missing runtime.
    let Ok(libdirs) = super::link::runtime_libdirs(cli) else {
        return Ok(());
    };
    if super::link::find_in_libdirs(&libdirs, super::link::RCGMP_RUNTIME_ARCHIVE).is_ok() {
        return Ok(());
    }
    let target = match &cli.target_triple {
        Some(triple) => format!("`{triple}`"),
        None => "the host target".to_owned(),
    };
    Err(format!(
        "`Nat` and `Int` need the rcgmp integer runtime, which is not available for {target}"
    ))
}

/// Finish the front leg from a ground MIR program: a `mir` dump, or lowering to
/// an MLIR module for `mlir` and beyond.
#[allow(clippy::too_many_arguments)]
pub(crate) fn finish_mir<'c, 'tcx>(
    context: &'c reussir_backend::melior::Context,
    tcx: &TyCtxt<'tcx>,
    target: Stage,
    name: &str,
    sources: Option<&SourceCache>,
    cli: &Cli,
    program: &mir::Program<'tcx>,
    defs: &DefTable,
    resolver: &dyn Resolver<TokenKey>,
) -> Result<Produced<'c>, String> {
    if target == Stage::Mir {
        let printer = match sources {
            Some(cache) if !cli.no_source_locations => {
                mir::print::Printer::with_sources(defs, resolver, cache)
            }
            _ => mir::print::Printer::new(defs, resolver),
        };
        return Ok(Produced::Text(printer.program(program)));
    }
    if target.is_linked() && program.uses_bigint() {
        check_rcgmp_runtime(cli)?;
    }
    // Names feed variable/function debug info; only meaningful with `-g`.
    let names = cli.debug.then_some(resolver);
    // The link step's view of the program: its exported trampolines — the
    // dynamic library's export surface, and where `#[main]`'s
    // `__reussir_main` shows up for the executable's entry-point check.
    let exports: Vec<String> = program
        .trampolines
        .iter()
        .filter(|t| !t.import)
        .map(|t| program.symbol(t.export).to_owned())
        .collect();
    // AOT linkage: internal / linkonce_odr definitions per the policy; the
    // trampolines and pub functions stay the object's external ABI surface.
    let linkage = LinkagePolicy::aot_for_triple(cli.target_triple.as_deref());
    let sanitizers: Vec<Sanitizer> = cli.sanitizer.iter().map(|&s| s.into()).collect();
    lower_modules(context, cli.codegen_units, exports, |context, index| {
        lower_or_render(
            lower_unit(
                context,
                tcx,
                program,
                sources,
                names,
                CodegenUnit {
                    index,
                    count: cli.codegen_units,
                },
                linkage,
                &sanitizers,
                cli.instrument_coverage,
            ),
            sources,
            name,
            cli.use_color(),
        )
    })
}

self_cell::self_cell! {
    struct OwnedModule {
        owner: Context,
        #[not_covariant]
        dependent: Module,
    }
}

pub(super) struct Unit(OwnedModule);

// SAFETY: Each unit owns a fresh context and its only module. Lowering
// removes its temporary diagnostic handlers before transfer. The worker
// gets exclusive access and drops the module before the context.
unsafe impl Send for Unit {}

impl Unit {
    pub(super) fn raw_context(&self) -> mlir_sys::MlirContext {
        self.0.borrow_owner().to_raw()
    }

    pub(super) fn run<R>(
        mut self,
        compile: impl for<'c> FnOnce(&'c Context, &mut Module<'c>) -> R,
    ) -> R {
        self.0.with_dependent_mut(compile)
    }
}

fn lower_modules<'c>(
    context: &'c Context,
    count: u32,
    exports: Vec<String>,
    lower: impl for<'unit> Fn(&'unit Context, u32) -> Result<Module<'unit>, String>,
) -> Result<Produced<'c>, String> {
    if count == 1 {
        return Ok(Produced::Module(lower(context, 0)?, Some(exports)));
    }
    let units = (0..count)
        .map(|index| {
            OwnedModule::try_new(reussir_backend::context_with_threading(false), |ctx| {
                lower(ctx, index)
            })
            .map(Unit)
        })
        .collect::<Result<_, _>>()?;
    Ok(Produced::Units(units, Some(exports)))
}

#[cfg(test)]
mod tests {
    #[test]
    fn frontend_features_are_registered() {
        for feature in reussir_core::feature::Feature::ALL {
            assert!(
                reussir_backend::features::all().any(|f| f.name == feature.name()),
                "{feature:?} is not in the compiler's feature registry"
            );
        }
    }
}
