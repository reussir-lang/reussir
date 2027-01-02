//! The back leg: take what the front leg produced — a text dump, one lowered
//! module, or per-unit MIR — through the MLIR pipeline and the LLVM backend
//! to the requested artifact, including the packaged (staticlib) and linked
//! (executable/dynlib) finishes.

use std::num::NonZeroUsize;
use std::path::{Path, PathBuf};

use rayon::prelude::*;
use reussir_backend::melior::Context;
use reussir_backend::melior::diagnostic::{Diagnostic, DiagnosticSeverity};

use reussir_backend::llvm::LlvmLowering;
use reussir_backend::melior::ir::Module;
use reussir_backend::melior::ir::attribute::StringAttribute;
use reussir_backend::melior::ir::operation::{
    OperationLike, OperationMutLike, OperationPrintingFlags,
};
use reussir_backend::pipeline::{self, LoweringOptions, OptLevel};
use reussir_backend_sys as sys;

use crate::{
    RelocMode, SanCovOptions, TargetMachine, TargetSpec, emit_to_file_with_sancov, ir_file,
};

use super::Produced;
use super::cli::{Cli, parse_transform_scripts, resolve_drop_order, write_output};
use super::frontend::Unit;
use super::link::{ScratchMembers, link_product, polyffi_paths};
use super::stage::{IrFormat, Stage, is_compressed_name};

/// The contents of the output file of a serialized stage.
fn serialize(text: String, stage: Stage, format: IrFormat) -> Result<Vec<u8>, String> {
    match (format, stage) {
        (IrFormat::Text, _) => Ok(text.into_bytes()),
        (IrFormat::Binary, Stage::Mir) => ir_file::mir_to_binary(&text),
        (IrFormat::Binary, _) => ir_file::hir_to_binary(&text),
    }
    .map_err(|e| format!("cannot write `{stage}` in binary form: {e}"))
}

/// The shared back leg from a produced text/module: write a text dump, or run
/// the MLIR lowering pipeline and emit the requested artifact.
#[allow(clippy::too_many_arguments)]
pub(crate) fn backend<'c>(
    cli: &Cli,
    context: &'c Context,
    produced: Produced<'c>,
    target: Stage,
    opt: OptLevel,
    reloc: RelocMode,
    sancov: Option<&SanCovOptions>,
    spec: &TargetSpec,
    name: &str,
    output: &Path,
) -> Result<bool, String> {
    let mut library = (target == Stage::Staticlib || target.is_linked())
        .then(|| ScratchMembers::new(output, cli.lto))
        .transpose()?;
    let exports = match produced {
        Produced::Module(mut module, exports) => {
            enable_remarks(cli, [context.to_raw()])?;
            let out = library.as_mut().map(ScratchMembers::next_member);
            backend_module(
                cli,
                context,
                &mut module,
                target,
                opt,
                reloc,
                sancov,
                spec,
                name,
                out.as_deref().unwrap_or(output),
            )?;
            exports
        }
        Produced::Units(units, exports) => {
            enable_remarks(cli, units.iter().map(Unit::raw_context))?;
            // Reserve archive members in unit order before dispatch.
            let jobs = units
                .into_iter()
                .enumerate()
                .map(|(index, unit)| {
                    let path = match &mut library {
                        Some(lib) => lib.next_member(),
                        None => unit_output(output, index),
                    };
                    (unit, path)
                })
                .collect();
            compile_units(cli, jobs, |ctx, module, out| {
                backend_module(
                    cli, ctx, module, target, opt, reloc, sancov, spec, name, out,
                )
            })?;
            exports
        }
        Produced::Text(text) => {
            let mut contents = serialize(text, target, cli.ir_format.unwrap_or_default())?;
            if is_compressed_name(output) {
                contents = ir_file::compress(&contents)?;
            }
            write_output(output, &contents)?;
            return Ok(true);
        }
    };
    if let Some(lib) = library {
        let machine = TargetMachine::new(spec, opt, reloc)?;
        if target == Stage::Staticlib {
            lib.finish(output, machine.triple())?;
        } else {
            link_product(
                cli,
                target,
                machine.triple(),
                exports.as_deref(),
                &lib,
                output,
            )?;
        }
    }
    Ok(true)
}

fn enable_remarks(
    cli: &Cli,
    contexts: impl IntoIterator<Item = mlir_sys::MlirContext>,
) -> Result<(), String> {
    let Some(path) = &cli.token_reuse_remarks else {
        return Ok(());
    };
    let contexts: Vec<_> = contexts.into_iter().collect();
    let path = path.to_string_lossy();
    let path_ref = mlir_sys::MlirStringRef {
        data: path.as_ptr().cast(),
        length: path.len(),
    };
    // SAFETY: All contexts live through this call. The streamer copies the path.
    if unsafe {
        sys::reussirContextsEnableTokenReuseRemarks(contexts.as_ptr(), contexts.len(), path_ref)
    } {
        Ok(())
    } else {
        Err(format!(
            "failed to initialize token-reuse remark output `{path}`"
        ))
    }
}

fn render_diagnostic(diagnostics: &mut String, diagnostic: Diagnostic<'_>) {
    use std::fmt::Write;
    let severity = match diagnostic.severity() {
        DiagnosticSeverity::Error => "error",
        DiagnosticSeverity::Warning => "warning",
        DiagnosticSeverity::Remark => "remark",
        DiagnosticSeverity::Note => "note",
    };
    let _ = writeln!(
        diagnostics,
        "{}: {severity}: {diagnostic}",
        diagnostic.location()
    );
    for i in 0..diagnostic.note_count() {
        if let Ok(note) = diagnostic.note(i) {
            let _ = writeln!(diagnostics, "{}: note: {note}", note.location());
        }
    }
}

fn compile_units(
    cli: &Cli,
    jobs: Vec<(Unit, PathBuf)>,
    compile: impl for<'c> Fn(&'c Context, &mut Module<'c>, &Path) -> Result<bool, String> + Sync,
) -> Result<(), String> {
    let workers = cli
        .worker_limit()
        .or_else(|| std::thread::available_parallelism().ok())
        .unwrap_or(NonZeroUsize::MIN)
        .get()
        .min(jobs.len());
    let run = |(index, (unit, output)): (usize, (Unit, PathBuf))| {
        let _span = tracing::debug_span!("codegen", unit = index).entered();
        let mut diagnostics = String::new();
        let result = unit.run(|ctx, module| {
            let handler = ctx.attach_diagnostic_handler(|diagnostic| {
                render_diagnostic(&mut diagnostics, diagnostic);
                true
            });
            let result = compile(ctx, module, &output);
            ctx.detach_diagnostic_handler(handler);
            result
        });
        (diagnostics, result)
    };
    let results: Vec<_> = if workers == 1 {
        jobs.into_iter().enumerate().map(run).collect()
    } else {
        let pool = rayon::ThreadPoolBuilder::new()
            .num_threads(workers)
            .stack_size(8 * 1024 * 1024)
            .build()
            .map_err(|e| format!("cannot start codegen workers: {e}"))?;
        pool.install(|| jobs.into_par_iter().enumerate().map(run).collect())
    };
    // Indexed collection preserves unit order even if later units finish first.
    for (diagnostics, result) in results {
        eprint!("{diagnostics}");
        result?;
    }
    Ok(())
}

#[allow(clippy::too_many_arguments)]
pub(crate) fn backend_module<'c>(
    cli: &Cli,
    context: &'c reussir_backend::melior::Context,
    module: &mut Module<'c>,
    target: Stage,
    opt: OptLevel,
    reloc: RelocMode,
    sancov: Option<&SanCovOptions>,
    spec: &TargetSpec,
    name: &str,
    output: &Path,
) -> Result<bool, String> {
    let saved_order = module
        .as_operation()
        .attribute("reussir.drop_order")
        .ok()
        .map(|attribute| {
            let value = StringAttribute::try_from(attribute)
                .map_err(|_| "reussir.drop_order must be a string".to_owned())?;
            value.value().parse()
        })
        .transpose()?;
    let drop_order = resolve_drop_order(cli, saved_order)?;
    module.as_operation_mut().set_attribute(
        "reussir.drop_order",
        StringAttribute::new(context, drop_order.as_str()).into(),
    );
    if let Some(options) = sancov {
        reussir_backend::sancov::prepare_module_scope(context, module, options)?;
    } else if cli.instrument_coverage {
        // Source coverage alone uses the same scope flags, with no fuzzing default.
        // A `.mlir` dump keeps the scope for the compile that resumes it.
        let scope = SanCovOptions {
            include: cli.coverage_include.clone(),
            exclude: cli.coverage_exclude.clone(),
            ..SanCovOptions::default()
        };
        reussir_backend::sancov::prepare_module_scope(context, module, &scope)?;
    }
    // A `.mlir` dump is the module as it stands, before the lowering pipeline.
    // Source coverage makes its regions from the locations, so keep them.
    if target == Stage::Mlir {
        let text = if cli.instrument_coverage {
            module
                .as_operation()
                .to_string_with_flags(OperationPrintingFlags::new().enable_debug_info(true, false))
                .map_err(|e| format!("{name}: failed to print the MLIR module: {e}"))?
        } else {
            module.as_operation().to_string()
        };
        write_output(output, text.as_bytes())?;
        return Ok(true);
    }

    // MLIR → LLVM leg: the target machine's data layout feeds the polymorphic-FFI
    // gather, which must run before the pipeline erases those ops, and is
    // stamped on the module so the pipeline's MLIR `DataLayout` queries compute
    // real target sizes and alignments.
    let machine = TargetMachine::new(spec, opt, reloc)?;
    pipeline::attach_target_spec(module, machine.data_layout(), machine.triple())?;
    // Variant box sizing is a per-type property now: an enum carries
    // `#[repr(fixed)]` (uniform max-arm) or defaults to per-constructor
    // sizing, threaded into the dialect variant record type's `fixed` flag —
    // no module-wide switch.
    // Closure WPD is guarded (speculative WholeProgramDevirt), hence sound
    // regardless of what other modules exist — a vtable this module has never
    // seen just takes the indirect fallback arm. Reserve it for the opt
    // levels that ask for whole-program effort anyway: the artifacts cost
    // compile time, and the type-test intrinsics only lower inside the
    // optimizing backend pipeline. Under multiple codegen units each unit
    // still only devirtualizes the families it can see whole, so the win
    // shrinks but nothing breaks.
    let closure_wpd = !cli.no_closure_wpd && matches!(opt, OptLevel::Aggressive | OptLevel::Size);
    let options = LoweringOptions {
        drop_order: Some(match drop_order {
            reussir_core::drop_order::DropOrder::Forward => pipeline::DropOrder::Forward,
            reussir_core::drop_order::DropOrder::Backward => pipeline::DropOrder::Backward,
        }),
        opt,
        reuse_token_across_call: cli.reuse_across_call,
        borrow_analysis: !cli.disable_borrow_analysis,
        instrument_nonlinear_ffi: cli.instrument_nonlinear_ffi,
        emit_token_reuse_remarks: cli.token_reuse_remarks.is_some(),
        nullary_variant_encoding: cli.nullary_variant_encoding.resolve(machine.triple()),
        pack_record_members: !cli.no_pack_record_members,
        closure_wpd,
        arm_sve: machine.has_arm_sve(),
        swizzle_lanes: machine.swizzle_lanes(),
        fallback_vscale: (!machine.has_scalable_vectors())
            .then(|| cli.fallback_vscale.resolve(&machine)),
        transform_scripts: parse_transform_scripts(&cli.transform_script)?,
        ..LoweringOptions::default()
    };
    if cli.instrument_coverage {
        tracing::debug!("instrumenting for source coverage");
        reussir_backend::source_coverage::instrument_module(context, module)?;
    }
    let optimize_ffi = !matches!(opt, OptLevel::None);
    tracing::debug!("gathering polymorphic FFI");
    let paths = polyffi_paths(cli)?;
    // MLIR drops warnings without a handler. Workers already collect them.
    let warnings = (cli.codegen_units == 1).then(|| {
        context.attach_diagnostic_handler(|diagnostic| {
            if matches!(diagnostic.severity(), DiagnosticSeverity::Warning) {
                eprint!("{diagnostic}");
                return true;
            }
            false
        })
    });
    let prepared = LlvmLowering::prepare(
        module,
        machine.data_layout(),
        machine.triple(),
        optimize_ffi,
        &paths,
    );
    if let Some(handler) = warnings {
        context.detach_diagnostic_handler(handler);
    }
    let prepared = prepared.map_err(|e| format!("{name}: {e}"))?;
    tracing::debug!("running the MLIR lowering pipeline");
    pipeline::run_lowering_pipeline(context, module, &options)
        .map_err(|e| format!("lowering pipeline failed: {e:?}"))?;
    if cli.instrument_coverage {
        reussir_backend::source_coverage::emit_unused_names(context, module)?;
    }

    // After the pipeline the module is the LLVM dialect; dump it before it is
    // translated out of MLIR. (`prepared`'s `Drop` releases the gathered FFI.)
    if target == Stage::MlirLlvm {
        drop(prepared);
        write_output(output, module.as_operation().to_string().as_bytes())?;
        return Ok(true);
    }

    tracing::debug!("translating to LLVM IR");
    let finalized = prepared
        .finish(module)
        .map_err(|e| format!("{name}: {e}"))?;
    let kind = target
        .output_kind(cli.lto)
        .expect("file-emitting or linked target past the mlir-llvm stage");
    tracing::debug!("optimizing and emitting the object");
    emit_to_file_with_sancov(
        finalized,
        &machine,
        opt,
        kind,
        sancov,
        cli.instrument_coverage,
        output,
    )?;
    tracing::debug!(output = %output.display(), "emitted");
    Ok(true)
}

/// The output path for codegen unit `index`: the unit index slots in before
/// the extension (`out/foo.o` → `out/foo.0.o`; no extension → `foo.0`).
pub(crate) fn unit_output(output: &Path, index: usize) -> PathBuf {
    match output.extension().and_then(|e| e.to_str()) {
        Some(ext) => output.with_extension(format!("{index}.{ext}")),
        None => output.with_extension(index.to_string()),
    }
}
