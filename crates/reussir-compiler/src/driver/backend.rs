//! The back leg: take what the front leg produced — a text dump, one lowered
//! module, or per-unit MIR — through the MLIR pipeline and the LLVM backend
//! to the requested artifact, including the packaged (staticlib) and linked
//! (executable/dynlib) finishes.

use std::path::{Path, PathBuf};

use jobserver::{Acquired, Client};
use reussir_backend::melior::Context;
use reussir_backend::melior::diagnostic::DiagnosticSeverity;

use reussir_backend::llvm::{LlvmLowering, PolyffiCache};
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
pub(crate) fn backend(
    cli: &Cli,
    jobserver: Option<Client>,
    produced: Produced,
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
        Produced::Units(units, exports) => {
            enable_remarks(cli, units.iter().map(Unit::raw_context))?;
            // Reserve archive members in unit order before dispatch.
            let jobs = units
                .into_iter()
                .enumerate()
                .map(|(index, unit)| {
                    let path = match &mut library {
                        Some(lib) => lib.next_member(),
                        None if cli.codegen_units == 1 => output.to_owned(),
                        None => unit_output(output, index),
                    };
                    (unit, path)
                })
                .collect();
            let cache = PolyffiCache::default();
            compile_units(cli, jobserver, jobs, |ctx, module, out| {
                backend_module(
                    cli, ctx, module, target, opt, reloc, sancov, spec, name, &cache, out,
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

/// Run `f` and collect the errors and warnings that it reports in `context`.
/// Without a handler, MLIR drops the warnings.
fn with_diagnostics<R>(context: &Context, f: impl FnOnce() -> R) -> (String, R) {
    let (sender, lines) = flume::unbounded();
    let handler = context.attach_diagnostic_handler(move |diagnostic| {
        let severity = match diagnostic.severity() {
            DiagnosticSeverity::Error => "error",
            DiagnosticSeverity::Warning => "warning",
            DiagnosticSeverity::Remark | DiagnosticSeverity::Note => return false,
        };
        // As MLIR's own handler, print no unknown location.
        let location = match diagnostic.location().to_string() {
            unknown if unknown == "loc(unknown)" => String::new(),
            known => format!("{known}: "),
        };
        let _ = sender.send(format!("{location}{severity}: {diagnostic}\n"));
        for note in (0..diagnostic.note_count()).filter_map(|i| diagnostic.note(i).ok()) {
            let _ = sender.send(format!("{}: note: {note}\n", note.location()));
        }
        true
    });
    let result = f();
    context.detach_diagnostic_handler(handler);
    (lines.drain().collect(), result)
}

/// Compile the units in index order. This thread is the first worker. Each
/// further worker holds a token of the jobserver, until no unit is left.
fn compile_units(
    cli: &Cli,
    jobserver: Option<Client>,
    jobs: Vec<(Unit, PathBuf)>,
    compile: impl for<'c> Fn(&'c Context, &mut Module<'c>, &Path) -> Result<(), String> + Sync,
) -> Result<(), String> {
    let workers = cli
        .worker_limit()
        .or_else(|| std::thread::available_parallelism().ok())
        .map_or(1, |limit| limit.get().min(jobs.len()));
    let (sender, units) = flume::unbounded();
    for job in jobs.into_iter().enumerate() {
        let _ = sender.send(job);
    }
    drop(sender);
    let (report, results) = flume::unbounded();
    let work = |_token: Option<Acquired>| {
        for (index, (unit, output)) in &units {
            let _span = tracing::debug_span!("codegen", unit = index).entered();
            let (text, result) = unit.run(|context, module| {
                with_diagnostics(context, || compile(context, module, &output))
            });
            // Start no further unit. The units before this one have started,
            // so the first error in unit order does not depend on the workers.
            if result.is_err() {
                units.drain();
            }
            let _ = report.send((index, text, result));
        }
    };
    tracing::debug!(
        workers,
        inherited = jobserver.is_some(),
        "codegen jobserver"
    );
    let scheduled = run_workers(workers, jobserver, work);
    let mut results: Vec<_> = results.drain().collect();
    results.sort_by_key(|&(index, ..)| index);
    for (_, text, result) in results {
        eprint!("{text}");
        result?;
    }
    scheduled.map_err(|e| format!("cannot start codegen workers: {e}"))
}

fn run_workers(
    workers: usize,
    jobserver: Option<Client>,
    work: impl Fn(Option<Acquired>) + Sync,
) -> std::io::Result<()> {
    if workers <= 1 {
        work(None);
        return Ok(());
    }
    let client = jobserver.map_or_else(|| Client::new(workers - 1), Ok)?;
    std::thread::scope(|scope| {
        let (sender, tokens) = std::sync::mpsc::channel();
        let helper = client.into_helper_thread(move |token| {
            let _ = sender.send(token);
        })?;
        let work = &work;
        let launcher = std::thread::Builder::new().spawn_scoped(scope, move || {
            for token in tokens {
                let token = token?;
                tracing::debug!("acquired codegen worker token");
                std::thread::Builder::new()
                    .stack_size(8 * 1024 * 1024)
                    .spawn_scoped(scope, move || work(Some(token)))?;
            }
            Ok(())
        })?;
        (1..workers).for_each(|_| helper.request_token());
        work(None);
        // Cancel pending requests before we wait for the launcher. Other
        // compiler processes can still hold all the tokens.
        drop(helper);
        launcher
            .join()
            .unwrap_or_else(|panic| std::panic::resume_unwind(panic))
    })
}

#[test]
fn extra_worker_borrows_the_parent_token() {
    let parent = Client::new(1).unwrap();
    let (send, recv) = flume::bounded(1);
    run_workers(2, Some(parent.clone()), |token| {
        if token.is_some() {
            send.send(parent.available().unwrap()).unwrap();
        } else {
            assert_eq!(recv.recv_timeout(std::time::Duration::from_secs(10)), Ok(0));
        }
    })
    .unwrap();
    assert_eq!(parent.available().unwrap(), 1);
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
    cache: &PolyffiCache,
    output: &Path,
) -> Result<(), String> {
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
        return Ok(());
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
    let prepared = LlvmLowering::prepare(
        module,
        machine.data_layout(),
        machine.triple(),
        optimize_ffi,
        &paths,
        cache,
    )
    .map_err(|e| format!("{name}: {e}"))?;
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
        return Ok(());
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
    Ok(())
}

/// The output path for codegen unit `index`: the unit index slots in before
/// the extension (`out/foo.o` → `out/foo.0.o`; no extension → `foo.0`).
pub(crate) fn unit_output(output: &Path, index: usize) -> PathBuf {
    match output.extension().and_then(|e| e.to_str()) {
        Some(ext) => output.with_extension(format!("{index}.{ext}")),
        None => output.with_extension(index.to_string()),
    }
}
