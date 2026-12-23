//! The Reussir lowering pipeline.
//!
//! Assembles the sequence of Reussir and upstream passes that lowers a Reussir
//! module down to the LLVM dialect, mirroring the backend's C++ pipeline. Each
//! pass is created through the Reussir C API and added to a melior pass manager,
//! with `func.func`-nested passes placed in their original order so the
//! interleaving with module-level passes is preserved.

use std::num::NonZeroU32;
use std::path::PathBuf;

use melior::Context;
use melior::ir::attribute::StringAttribute;
use melior::ir::operation::{OperationLike, OperationMutLike};
use melior::ir::{BlockLike, Identifier, Module, Operation};
use melior::pass::{Pass, PassManager};

use reussir_backend_sys as sys;

use crate::features;

const DROP_ORDER_ATTR: &str = "reussir.drop_order";

/// Temporary module marker set by codegen when source contains inline transforms.
pub const INLINE_TRANSFORM_ATTR: &str = "reussir.inline_transform";
/// Embedded transform entry point invoked at the kernel anchor.
pub const INLINE_TRANSFORM_ENTRY_POINT: &str = "__reussir_inline_transform";

/// Optimization level for the lowering pipeline, matching the backend's
/// `ReussirOptOption` C enum.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum OptLevel {
    /// No optimization; the optimization-only prologue passes are skipped.
    None,
    /// Default optimization.
    Default,
    /// Aggressive optimization; also runs the unique-carrying recursion analysis.
    Aggressive,
    /// Optimize for size.
    Size,
    /// Lower for the TPDE fast back end.
    Tpde,
}

impl OptLevel {
    /// Whether the optimization-only prologue (inliner and friends) runs.
    fn runs_optimization(self) -> bool {
        !matches!(self, OptLevel::None)
    }

    /// Optional kernel simplification and donation inference are skipped for
    /// unoptimized and fast-compilation modes. Required packaging and explicit
    /// donation contracts still run at every level.
    fn optimizes_device_kernels(self) -> bool {
        matches!(self, Self::Default | Self::Aggressive | Self::Size)
    }

    /// This level as its matching `ReussirOptOption` C enum value — the contract
    /// the LLVM-IR-level backend pipeline (`reussirRunBackendLLVMPipeline`)
    /// expects. Owned here so callers (the JIT, the AOT compiler) need not
    /// re-encode it.
    pub fn as_reussir_opt_option(self) -> core::ffi::c_int {
        match self {
            OptLevel::None => 0,
            OptLevel::Default => 1,
            OptLevel::Aggressive => 2,
            OptLevel::Size => 3,
            OptLevel::Tpde => 4,
        }
    }
}

/// How nullary variants of shared rc-boxed enums are represented.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum NullaryVariantEncoding {
    /// Legacy layout: every construction heap-allocates a refcounted box.
    Boxed,
    /// Unboxed immediate whose top byte is `tag + 1` and whose low bits
    /// point at a per-tag dummy box. Hard-depends on the hardware ignoring
    /// the pointer's top byte on data accesses (aarch64 TBI); the top byte
    /// doubles as a dereference-free FFI tag decode.
    Tbi,
    /// Unboxed immediate that *is* the per-tag dummy box address, with an
    /// immortal refcount recognized by magnitude. No architectural
    /// dependency (works on any target, including wasm32); foreign code
    /// sees a layout-compatible box.
    Immortal,
}

/// A named interception point in the lowering pipeline where user-supplied
/// transform-dialect scripts run (issue #349). Each anchor is a documented,
/// stable IR contract: scripts see the module at that abstraction level and
/// must leave it consumable by the passes that follow.
///
/// A script targeting an anchor must define the anchor's entry point,
/// `transform.named_sequence @__reussir_anchor_<name>(%payload)`, in a module
/// carrying the `transform.with_named_sequence` attribute. Distinct anchors
/// have distinct entry points, so scripts for several anchors can coexist in
/// the context-wide transform library.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum Anchor {
    /// Before any Reussir pass: pure `reussir`-dialect IR straight from
    /// codegen, no tokens instantiated yet. For whole-program structural
    /// rewrites and custom analyses.
    Entry,
    /// After the Reussir-level passes (both `ConvertToSTD` runs and the
    /// polymorphic-FFI compile are done), before the LLVM descent begins:
    /// array kernels are plain memref/scf/arith loop nests. The main
    /// scheduling surface — tiling, unrolling, fusion.
    Kernel,
}

impl Anchor {
    /// The anchor's user-facing name, as written in `--transform-script
    /// <file>@<name>`.
    pub fn name(self) -> &'static str {
        match self {
            Anchor::Entry => "entry",
            Anchor::Kernel => "kernel",
        }
    }

    /// The transform entry point the interpreter runs at this anchor:
    /// `__reussir_anchor_<name>`.
    pub fn entry_point(self) -> &'static str {
        match self {
            Anchor::Entry => "__reussir_anchor_entry",
            Anchor::Kernel => "__reussir_anchor_kernel",
        }
    }

    /// Parses a user-facing anchor name (`entry`/`kernel`).
    pub fn parse(name: &str) -> Option<Anchor> {
        match name {
            "entry" => Some(Anchor::Entry),
            "kernel" => Some(Anchor::Kernel),
            _ => None,
        }
    }
}

/// Order in which generated destruction visits managed children.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum DropOrder {
    Forward,
    #[default]
    Backward,
}

impl DropOrder {
    pub const fn as_str(self) -> &'static str {
        match self {
            Self::Forward => "forward",
            Self::Backward => "backward",
        }
    }
}

fn resolve_drop_order(
    module: &Module<'_>,
    requested: Option<DropOrder>,
) -> Result<DropOrder, melior::Error> {
    let saved = module
        .as_operation()
        .attribute(DROP_ORDER_ATTR)
        .ok()
        .map(
            |attribute| match StringAttribute::try_from(attribute)?.value() {
                "forward" => Ok(DropOrder::Forward),
                "backward" => Ok(DropOrder::Backward),
                value => Err(melior::Error::AttributeParse(format!(
                    "invalid reussir.drop_order `{value}`"
                ))),
            },
        )
        .transpose()?;
    if let (Some(requested), Some(saved)) = (requested, saved)
        && requested != saved
    {
        return Err(melior::Error::AttributeParse(
            "drop order conflicts with serialized module policy".into(),
        ));
    }
    Ok(saved.or(requested).unwrap_or_default())
}

/// The scale a scalable vector takes on a target without scalable vectors
/// in [`LoweringOptions::default`], which knows no target machine; `rrc` takes
/// the scale from its target instead. With it `Simd<[u8; [16]]>` is 64 bytes: one
/// AVX-512 register, two AVX2 ones, four of SSE2 or NEON. The default of the
/// `scale` option of `reussir-fix-vector-scale` is the same number.
pub const DEFAULT_FALLBACK_VSCALE: NonZeroU32 = NonZeroU32::new(4).unwrap();

/// Knobs for [`run_lowering_pipeline`].
#[derive(Clone, Debug)]
pub struct LoweringOptions {
    /// Override destruction order, rejecting conflicts with serialized modules.
    /// Unset preserves module metadata, or defaults to backward.
    pub drop_order: Option<DropOrder>,
    /// Optimization level.
    pub opt: OptLevel,
    /// Allow the token-reuse pass to reuse tokens across function calls.
    pub reuse_token_across_call: bool,
    /// Pass counted arguments borrowed where the caller keeps them
    /// (`reussir-borrow-specialization`, optimizing levels only). On by
    /// default; `rrc` turns it off with `--disable-borrow-analysis`.
    pub borrow_analysis: bool,
    /// Emit structured decisions from the token-reuse pass. A driver enabling
    /// this must install a remark streamer on the MLIR context.
    pub emit_token_reuse_remarks: bool,
    /// How nullary variants of shared rc-boxed enums are encoded. `rrc`
    /// exposes this as `--nullary-variant-encoding`; embedders (REPL/JIT,
    /// tests) default to [`NullaryVariantEncoding::Boxed`].
    pub nullary_variant_encoding: NullaryVariantEncoding,
    /// Run the invariant-group analysis pass.
    pub enable_invariant_analysis: bool,
    /// Lower vectors with the Arm SVE legalizations. Set for an AArch64
    /// target that has SVE.
    pub arm_sve: bool,
    /// The scale a scalable vector takes on a target without scalable
    /// vectors, where it is lowered as a fixed vector. `None` for a target
    /// that has them.
    pub fallback_vscale: Option<NonZeroU32>,
    /// The lanes of the widest vector of bytes that the target shuffles by
    /// a computed index with one instruction; zero when it has none. It is
    /// the value of `core::simd::swizzle_lanes`.
    pub swizzle_lanes: u32,
    /// Lay out compound record members in packed physical order (descending
    /// storage alignment) rather than declaration order. On by default — the
    /// layout contract external consumers compile against; `rrc` exposes the
    /// off switch as `--no-pack-record-members`.
    pub pack_record_members: bool,
    /// Transform-dialect scripts to run, each at its [`Anchor`]. Empty means
    /// zero overhead: no transform pass is added and the pipeline is exactly
    /// the fixed pass list. `rrc` exposes this as `--transform-script`.
    pub transform_scripts: Vec<(Anchor, PathBuf)>,
    /// Instrument non-linear ffi/array usage: before every FFI-import call
    /// that consumes an rc'd `ffi_object`/`array` argument, check the
    /// reference count and report the call's source location to the runtime
    /// (`__reussir_report_nonlinear_usage`) when it is not one — the
    /// signature that the foreign side degrades to copy-on-write instead of
    /// updating in place. Purely diagnostic; `rrc` exposes it as
    /// `--instrument-nonlinear-ffi`.
    pub instrument_nonlinear_ffi: bool,
    /// Emit whole-program devirtualization artifacts for closures (a `!type`
    /// id per vtable, keyed by return type, plus a call-site type test at
    /// every indirect eval/clone/drop). The backend pipeline's SPECULATIVE
    /// `WholeProgramDevirt` then folds single-implementation families into
    /// guarded direct calls — sound on any world (a vtable the module has
    /// never seen takes the indirect fallback arm), so this is a pure
    /// compile-time/perf knob, not a soundness gate. Off by default; `rrc`
    /// enables it at the opt levels that ask for whole-program effort.
    pub closure_wpd: bool,
}

impl Default for LoweringOptions {
    fn default() -> Self {
        Self {
            opt: OptLevel::Default,
            drop_order: None,
            reuse_token_across_call: false,
            // Off by default while it is being evaluated.
            borrow_analysis: true,
            emit_token_reuse_remarks: false,
            // Boxed by default: only target-aware drivers (rrc) pick an
            // immediate encoding, so embedders (REPL/JIT, tests) keep the
            // boxed layout untouched.
            nullary_variant_encoding: NullaryVariantEncoding::Boxed,
            // Off by default, mirroring the C++ `createLoweringPipeline`
            // (`enableInvariantAnalysis = false`).
            enable_invariant_analysis: false,
            arm_sve: false,
            fallback_vscale: Some(DEFAULT_FALLBACK_VSCALE),
            swizzle_lanes: 0,
            // On by default: packed layout is the shipped default and the
            // layout contract; only an explicit driver flag turns it off.
            pack_record_members: true,
            transform_scripts: Vec::new(),
            // Off by default: instrumentation is an explicit diagnostic
            // request.
            instrument_nonlinear_ffi: false,
            // Off by default: embedders opt in explicitly; `rrc` turns it on
            // at `-O aggressive`/`-O size`.
            closure_wpd: false,
        }
    }
}

/// Stamps `module` with the target's layout facts — the `llvm.data_layout`
/// string, the `llvm.target_triple`, and the translated `dlti.dl_spec` that
/// MLIR `DataLayout` queries read. Call it before [`run_lowering_pipeline`]:
/// without the spec MLIR falls back to conservative defaults (e.g. `i64` at
/// ABI alignment 4), so every size and alignment the pipeline computes —
/// allocation sizes, spill alignments, load/store alignment annotations —
/// understates the target.
pub fn attach_target_spec(module: &Module, data_layout: &str, triple: &str) -> Result<(), String> {
    let data_layout = std::ffi::CString::new(data_layout)
        .map_err(|_| "data layout contains a NUL byte".to_string())?;
    let triple = std::ffi::CString::new(triple)
        .map_err(|_| "target triple contains a NUL byte".to_string())?;
    // SAFETY: `module` is live for the call, and both strings are
    // NUL-terminated; the CAPI only reads them to build attributes.
    let ok = unsafe {
        sys::reussirModuleAttachTargetSpec(module.to_raw(), data_layout.as_ptr(), triple.as_ptr())
    };
    if ok {
        Ok(())
    } else {
        Err(format!(
            "invalid data layout string `{}`",
            data_layout.to_string_lossy()
        ))
    }
}

// Wraps a Reussir C API pass factory result as a melior pass.
fn pass(raw: sys::mlir_sys::MlirPass) -> Pass {
    // SAFETY: the C API returns a freshly created, owned MlirPass.
    unsafe { Pass::from_raw(raw) }
}

// Views a string as the borrowed MlirStringRef the C API takes; `s` must
// outlive every use of the result.
fn string_ref(s: &str) -> sys::mlir_sys::MlirStringRef {
    sys::mlir_sys::MlirStringRef {
        data: s.as_ptr().cast(),
        length: s.len(),
    }
}

/// A small DSL describing the lowering pipeline as a declarative list of steps,
/// so the layout reads top-to-bottom instead of being buried in builder calls.
///
/// Each step is one of:
/// * `module: <factory>;` — a module-level pass;
/// * `func: <factory>;` — a pass nested under `func.func`;
/// * `if <cond> => { <steps> }` — a group run only when `<cond>` holds.
///
/// `<factory>` is a Reussir C API pass factory (an `unsafe` call); the macro
/// wraps each one and hands the resulting [`Pass`] to the pass manager. The
/// first argument names the [`PassManager`] to build into.
macro_rules! lowering_pipeline {
    // Done.
    ($pm:ident) => {};
    ($pm:ident,) => {};
    // Module-level pass.
    ($pm:ident, module: $factory:expr; $($rest:tt)*) => {{
        // SAFETY: each factory returns a freshly created, owned MlirPass.
        $pm.add_pass(pass(unsafe { $factory }));
        lowering_pipeline!($pm, $($rest)*);
    }};
    // Pass nested under `func.func`.
    ($pm:ident, func: $factory:expr; $($rest:tt)*) => {{
        // SAFETY: each factory returns a freshly created, owned MlirPass.
        $pm.nested_under("func.func").add_pass(pass(unsafe { $factory }));
        lowering_pipeline!($pm, $($rest)*);
    }};
    // Group of steps gated on a pattern, which may bind for them.
    ($pm:ident, if let $pattern:pat = $value:expr => { $($body:tt)* } $($rest:tt)*) => {{
        if let $pattern = $value {
            lowering_pipeline!($pm, $($body)*);
        }
        lowering_pipeline!($pm, $($rest)*);
    }};
    // Group of steps gated on a condition.
    ($pm:ident, if $cond:expr => { $($body:tt)* } $($rest:tt)*) => {{
        if $cond {
            lowering_pipeline!($pm, $($body)*);
        }
        lowering_pipeline!($pm, $($rest)*);
    }};
}

/// Runs the full Reussir lowering pipeline on `module`, leaving it in the LLVM
/// dialect ready for translation to LLVM IR.
pub fn run_lowering_pipeline(
    context: &Context,
    module: &mut Module,
    options: &LoweringOptions,
) -> Result<(), melior::Error> {
    let drop_order = resolve_drop_order(module, options.drop_order)?;
    module.as_operation_mut().set_attribute(
        DROP_ORDER_ATTR,
        StringAttribute::new(context, drop_order.as_str()).into(),
    );
    let drop_order_ref = melior::StringRef::new(drop_order.as_str()).to_raw();
    let inline_transform = module.as_operation().has_attribute(INLINE_TRANSFORM_ATTR);
    if inline_transform {
        let _ = module
            .as_operation_mut()
            .remove_attribute(INLINE_TRANSFORM_ATTR);
    }
    let _span = tracing::debug_span!(
        "reussir_lowering",
        opt = ?options.opt,
        reuse_token_across_call = options.reuse_token_across_call,
        borrow_analysis = options.borrow_analysis,
        emit_token_reuse_remarks = options.emit_token_reuse_remarks,
        enable_invariant_analysis = options.enable_invariant_analysis,
        nullary_variant_encoding = ?options.nullary_variant_encoding,
        pack_record_members = options.pack_record_members,
        instrument_nonlinear_ffi = options.instrument_nonlinear_ffi,
        inline_transform,
    )
    .entered();

    // Record-member packing is a whole-compilation layout contract held on the
    // context-loaded dialect; set it once before any pass computes a layout.
    // SAFETY: `context` is live for the call; the CAPI only loads the Reussir
    // dialect and sets a bool on it.
    unsafe {
        sys::reussirContextSetPackRecordMembers(context.to_raw(), options.pack_record_members);
    }

    let manager = PassManager::new(context);
    // Verbose runs get per-pass `[mlir-pass] begin/end` progress on stderr, so
    // a wedged or pathological pass is locatable from a captured log alone
    // (the last `begin` without an `end` names it).
    // SAFETY: `manager` outlives the call; the CAPI attaches an owned
    // instrumentation to the pass manager.
    if tracing::enabled!(tracing::Level::DEBUG) {
        unsafe { sys::reussirPassManagerAttachPhaseLogger(manager.to_raw()) };
    }

    // Transform scripts, marshalled for the C API: every script file is
    // preloaded into the context's transform library up front (one pass, all
    // paths), then each anchor with at least one script runs the interpreter
    // with that anchor's `__reussir_anchor_<name>` entry point. The `String`s
    // must stay alive until the factories below have copied them.
    let script_paths: Vec<String> = options
        .transform_scripts
        .iter()
        .map(|(_, path)| path.to_string_lossy().into_owned())
        .collect();
    let script_refs: Vec<sys::mlir_sys::MlirStringRef> =
        script_paths.iter().map(|s| string_ref(s)).collect();
    let at_anchor = |anchor: Anchor| options.transform_scripts.iter().any(|(a, _)| *a == anchor);

    lowering_pipeline!(manager,
        if !script_refs.is_empty() => {
            module: sys::reussirCreateTransformPreloadLibraryPass(
                script_refs.as_ptr(),
                script_refs.len() as isize,
            );
        }

        // `entry` anchor: pure reussir-dialect IR straight from codegen,
        // before any Reussir pass.
        if at_anchor(Anchor::Entry) => {
            module: sys::reussirCreateTransformInterpreterPass(
                string_ref(Anchor::Entry.entry_point()),
            );
        }

        // Nullary variants of shared rc-boxed enums become tagged pointer
        // immediates. Must run before any uniqueness/token pass so no
        // provenance or allocation token is ever attached to a rewritten
        // construction.
        if options.nullary_variant_encoding != NullaryVariantEncoding::Boxed => {
            module: sys::reussirCreateSpecialPointerTagPass(
                options.nullary_variant_encoding == NullaryVariantEncoding::Immortal,
            );
        }

        // Package device kernels before host inlining or scalar optimization.
        module: sys::reussirCreatePreparePjrtPass(options.opt.optimizes_device_kernels());

        // Optimization-only prologue.
        if options.opt.runs_optimization() => {
            // Borrowing reads frontend IR (plain retains and releases, no
            // tokens or destructuring decrements), so it comes first; the
            // inliner and UCRA then see the borrowed clones.
            if options.borrow_analysis => {
                module: sys::reussirCreateBorrowSpecializationPass();
            }
            if options.opt == OptLevel::Aggressive => {
                module: sys::reussirCreateUniqueCarryingRecursionAnalysisPass();
            }
            // Schedule fresh owned constructions while source-level call
            // structure is still present. Complete-owner scheduling and
            // fusion remain in the late post-dispatch phase.
            func:   sys::reussirCreateEarlyPartialMovePass();
            module: sys::reussirCreateDefaultInlinerPass();
            // Beta-reduce the closure chains the inliner just made visible:
            // create→apply→eval collapses to the spliced body, and chained
            // uniqueness checks collapse into one (fused eval). Must run
            // before token instantiation / closure outlining, while create
            // bodies are still inline regions. Aggressive-only: inlining
            // closure bodies detaches the code from the closure abstraction
            // the programmer wrote, which hurts debuggability.
            if options.opt == OptLevel::Aggressive => {
                module: sys::reussirCreateClosureBetaReductionPass();
            }
            // Drop the private functions nothing calls any more: the ones
            // the inliner inlined everywhere, and originals whose calls all
            // went to a specialized clone (UCRA's `.unique`). Everything after
            // this point would otherwise process them, and only LLVM would
            // delete them. `pub` functions are public symbols and stay.
            module: sys::reussirCreateSymbolDCEPass();
        }

        // Simplify extents before instantiating tokens. Cleanup after decrement
        // expansion would erase the still-unused donor results before reuse
        // can assign or free them.
        module: sys::reussirCreateSCCPPass();
        module: sys::reussirCreateCanonicalizerPass();
        module: sys::reussirCreateCSEPass();

        // Reussir-level transformation and analysis. Only the acceptor side
        // of token instantiation runs here; producer tokens are typed from
        // the decrement's destructuring attributes, so they are instantiated
        // after the passes that pin decrements (dispatch fusion, partial
        // move) -- see the producer phase below.
        func:   sys::reussirCreateTokenInstantiationPass(true, false);
        module: sys::reussirCreateClosureOutliningPass();
        module: sys::reussirCreateRegionPatternsPass(drop_order_ref);
        // Fuse pattern-match consumption into destructuring decrements before
        // the cancellation pass (which cancels `inc; destructuring dec` into
        // borrow semantics) and the decrement expansion (which expands the
        // tagged decs shallowly). The late PartialMove phase must follow
        // dispatch fusion: variant fusion exposes adjacent
        // compound-consumption sites that do not exist in the early IR.
        func:   sys::reussirCreateRcDispatchFusionPass();
        func:   sys::reussirCreatePartialMovePass();
        // Producer phase of token instantiation: every decrement is now
        // pinned or provably not, so its token result gets its final type
        // (the arm's exact cell for a destructuring decrement instead of the
        // dynamic `token<align, ?>` an earlier instantiation would freeze).
        func:   sys::reussirCreateTokenInstantiationPass(false, true);
        func:   sys::reussirCreateIncDecCancellationPass();
        module: sys::reussirCreatePjrtDonationPass(options.opt.optimizes_device_kernels());
        module: sys::reussirCreateRcDecrementExpansionPass(drop_order_ref);
        func:   sys::reussirCreateInferVariantTagPass();
        module: sys::reussirCreateAcquireDropExpansionPass(
            false,
            false,
            false,
            drop_order_ref,
        );
        // Materialize Cell accesses and their ownership effects before the
        // second inc/dec cancellation phase.
        module: sys::reussirCreateConvertToSTDPass(false);
        func:   sys::reussirCreateIncDecCancellationPass();

        // Second acquire/drop expansion phase: expand decrements and outline
        // record drops.
        module: sys::reussirCreateAcquireDropExpansionPass(
            true,
            true,
            options.opt != OptLevel::Tpde,
            drop_order_ref,
        );
        func:   sys::reussirCreateTokenReusePass(
            options.reuse_token_across_call,
            options.emit_token_reuse_remarks,
        );
        module: sys::reussirCreateSCCPPass();
        module: sys::reussirCreateCanonicalizerPass();
        func: sys::reussirCreateLoopInvariantCodeMotionPass();
        module: sys::reussirCreateConvertToSTDPass(true);
        // Arbitrary-precision integer operations expand into SCF fast paths
        // and runtime calls with the rest of the standard conversion, once
        // the Reussir-level RC work has emitted their retains and releases.
        if features::enabled("rcgmp") => {
            module: sys::reussirCreateConvertRCGMPToSCFPass();
        }
        func:   sys::reussirCreateRcCreateSinkPass();
        func:   sys::reussirCreateRcCreateFusionPass();
        module: sys::reussirCreateTRMCRecursionAnalysisPass();
        // After every rc optimization pass (cancellation, token reuse,
        // create sink/fusion), so the count each check observes is the
        // final one, and before the scf dialect is lowered away.
        if options.instrument_nonlinear_ffi => {
            module: sys::reussirCreateInstrumentNonlinearFFIPass();
        }
        module: sys::reussirCreateCompilePolymorphicFFIPass(false);

        // `kernel` anchor: the Reussir-level work is done (both
        // ConvertToSTD runs, FFI compiled) and the LLVM descent has not
        // begun — array kernels are plain memref/scf/arith loop nests, the
        // transform dialect's home turf. Runs before the invariant analysis
        // so that pass sees the scheduled IR.
        if inline_transform => {
            module: sys::reussirCreateTransformInterpreterPass(
                string_ref(INLINE_TRANSFORM_ENTRY_POINT),
            );
        }
        if at_anchor(Anchor::Kernel) => {
            module: sys::reussirCreateTransformInterpreterPass(
                string_ref(Anchor::Kernel.entry_point()),
            );
        }

        if options.enable_invariant_analysis => {
            func: sys::reussirCreateInvariantGroupAnalysisPass();
        }

        // Lower to the LLVM dialect.
        // Keep subviews visible to kernel scheduling, then use upstream
        // expansion for their offset/stride arithmetic before LLVM lowering.
        // Remove statically failing projection branches before expansion can
        // fold an unreachable negative index into an invalid static offset.
        module: sys::reussirCreateCanonicalizerPass();
        module: sys::reussirCreateExpandStridedMetadataPass();
        module: sys::reussirCreateLowerAffinePass();
        module: sys::reussirCreateCanonicalizerPass();
        module: sys::reussirCreateControlFlowSinkPass();
        module: sys::reussirCreateSCFToControlFlowPass();
        if let Some(scale) = options.fallback_vscale => {
            module: sys::reussirCreateFixVectorScalePass(scale.get());
        }
        module: sys::reussirCreateBasicOpsLoweringPass(options.closure_wpd, options.swizzle_lanes);
        if options.arm_sve => {
            func: sys::reussirCreateArmSVELegalizeVectorStoragePass();
        }
        module: sys::reussirCreateConvertVectorToLLVMPass(options.arm_sve);
        module: sys::reussirCreateConvertToLLVMPass();
        module: sys::reussirCreateReconcileUnrealizedCastsPass();
        // Convert fused Reussir debug-info attributes to LLVM DI now that
        // functions are `llvm.func`; a function's DI only survives translation
        // once its `llvm.func` carries a `DISubprogram`.
        module: sys::reussirCreateDebugInfoConversionPass();
        module: sys::reussirCreateCSEPass();
        module: sys::reussirCreateCanonicalizerPass();
    );

    tracing::trace!("running Reussir lowering pipeline");
    let result = manager.run(module);
    if result.is_ok() && inline_transform {
        erase_inline_transform_schedule(context, module);
    }
    match &result {
        Ok(()) => tracing::debug!("lowered module to the LLVM dialect"),
        Err(error) => tracing::error!(?error, "lowering pipeline failed"),
    }
    result
}

fn erase_inline_transform_schedule(context: &Context, module: &mut Module) {
    let sequence = Identifier::new(context, "transform.named_sequence");
    let body = module.body();
    let mut operation = body.first_operation_mut();
    while let Some(mut current) = operation {
        operation = current.next_in_block_mut();
        if current.name() == sequence {
            let raw = current.to_raw();
            current.remove_from_parent();
            // SAFETY: detaching leaves this live operation without an owner;
            // wrapping it transfers ownership so dropping destroys it.
            drop(unsafe { Operation::from_raw(raw) });
        }
    }
    let _ = module
        .as_operation_mut()
        .remove_attribute("transform.with_named_sequence");
}

#[cfg(test)]
mod tests {
    use super::*;
    use melior::ir::operation::OperationLike;

    #[test]
    fn scf_to_cf_disables_rollback() {
        let context = crate::context();
        let manager = PassManager::new(&context);
        lowering_pipeline!(manager, module: sys::reussirCreateSCFToControlFlowPass(););
        // Small functional examples pass in either mode. Guard the setting
        // avoiding quadratic rollback storage without a timing/RSS threshold.
        assert!(
            manager
                .as_operation_pass_manager()
                .to_string()
                .contains("allow-pattern-rollback=false")
        );
    }

    #[test]
    fn scf_to_cf_matches_rollback_on_chained_and_nested_control_flow() {
        use std::fmt::Write;

        let context = crate::context();
        let mut source = String::from(
            r#"module {
              func.func @test(%condition: i1, %selector: index, %x0: i64) -> i64 {
                %zero = arith.constant 0 : index
                %one = arith.constant 1 : index
            "#,
        );
        // Every result feeds the next split. Keep this a modest correctness
        // fixture; historical large-input memory measurements are not CI limits.
        for i in 0..32 {
            let next = i + 1;
            writeln!(
                source,
                r#"%x{next} = scf.if %condition -> (i64) {{
                  %value = scf.index_switch %selector -> i64
                    case 0 {{ scf.yield %x{i} : i64 }}
                    default {{
                      %loop = scf.for %iv = %zero to %selector step %one
                          iter_args(%acc = %x{i}) -> (i64) {{
                        %sum = arith.addi %acc, %acc : i64
                        scf.yield %sum : i64
                      }}
                      scf.yield %loop : i64
                    }}
                  scf.yield %value : i64
                }} else {{ scf.yield %x{i} : i64 }}"#,
            )
            .unwrap();
        }
        source.push_str("return %x32 : i64\n}}");
        let mut actual = Module::parse(&context, &source).expect("module should parse");
        let mut reference = Module::parse(&context, &source).expect("module should parse");

        let manager = PassManager::new(&context);
        lowering_pipeline!(manager, module: sys::reussirCreateSCFToControlFlowPass(););
        manager.run(&mut actual).expect("no-rollback lowering");
        assert!(actual.as_operation().verify());

        melior::utility::register_all_passes();
        let manager = PassManager::new(&context);
        melior::utility::parse_pass_pipeline(
            manager.as_operation_pass_manager(),
            "builtin.module(convert-scf-to-cf{allow-pattern-rollback=true})",
        )
        .expect("rollback-enabled pipeline should parse");
        manager.run(&mut reference).expect("rollback lowering");
        assert!(reference.as_operation().verify());

        let actual = actual.as_operation().to_string();
        assert!(!actual.contains("scf."));
        assert_eq!(actual, reference.as_operation().to_string());
    }

    #[test]
    fn drop_order_preserves_module_metadata_and_rejects_conflicts() {
        let context = crate::context();
        let module = Module::parse(&context, "module {}").unwrap();
        assert_eq!(
            resolve_drop_order(&module, None).unwrap(),
            DropOrder::Backward
        );
        assert_eq!(
            resolve_drop_order(&module, Some(DropOrder::Forward)).unwrap(),
            DropOrder::Forward
        );
        let module = Module::parse(
            &context,
            r#"module attributes {reussir.drop_order = "forward"} {}"#,
        )
        .unwrap();
        assert_eq!(
            resolve_drop_order(&module, None).unwrap(),
            DropOrder::Forward
        );
        assert!(resolve_drop_order(&module, Some(DropOrder::Backward)).is_err());
        let module = Module::parse(
            &context,
            r#"module attributes {reussir.drop_order = "invalid"} {}"#,
        )
        .unwrap();
        assert!(resolve_drop_order(&module, None).is_err());
    }

    #[test]
    fn lowers_simple_module_to_llvm_dialect() {
        let context = crate::context();

        let source = r#"
            module {
              func.func @answer() -> i32 {
                %0 = arith.constant 42 : i32
                func.return %0 : i32
              }
            }
        "#;
        let mut module = Module::parse(&context, source).expect("module should parse");

        run_lowering_pipeline(&context, &mut module, &LoweringOptions::default())
            .expect("pipeline should succeed");

        assert!(module.as_operation().verify());
        // After lowering, the function is an llvm.func rather than a func.func.
        let rendered = module.as_operation().to_string();
        assert!(rendered.contains("llvm.func @answer"), "got:\n{rendered}");
    }

    #[test]
    fn preserves_ffi_cleanup_used_by_record_drop() {
        let source = r#"
            !handle = !reussir.rc<!reussir.ffi_object<"T", @drop>>
            !wrapper = !reussir.rc<!reussir.record<compound "Wrapper" {!handle}>>
            module {
              func.func private @drop(!handle)
              func.func private @make() -> !wrapper
              func.func @use() {
                %x = func.call @make() : () -> !wrapper
                reussir.rc.dec(%x : !wrapper) cleanup(@drop)
                return
              }
            }
        "#;
        for opt in [OptLevel::Default, OptLevel::Aggressive] {
            let context = crate::context();
            let mut module = Module::parse(&context, source).expect("module should parse");
            let options = LoweringOptions {
                opt,
                ..LoweringOptions::default()
            };
            run_lowering_pipeline(&context, &mut module, &options)
                .expect("record cleanup should retain its FFI hook");
            assert!(module.as_operation().verify());
            let rendered = module.as_operation().to_string();
            assert!(rendered.contains("llvm.call @drop"), "{opt:?}:\n{rendered}");
        }
    }

    #[test]
    fn preserves_ffi_cleanup_used_by_ref_drop() {
        let source = r#"
            !handle = !reussir.rc<!reussir.ffi_object<"T", @drop>>
            !wrapper = !reussir.record<compound "Wrapper" [value] {!handle}>
            module {
              func.func private @drop(!handle)
              func.func private @make() -> !wrapper
              func.func @use() {
                %x = func.call @make() : () -> !wrapper
                %ref = reussir.ref.spilled(%x : !wrapper) : !reussir.ref<!wrapper>
                reussir.ref.drop(%ref : !reussir.ref<!wrapper>) cleanup(@drop)
                return
              }
            }
        "#;
        for opt in [OptLevel::Default, OptLevel::Aggressive] {
            let context = crate::context();
            let mut module = Module::parse(&context, source).expect("module should parse");
            let options = LoweringOptions {
                opt,
                ..LoweringOptions::default()
            };
            run_lowering_pipeline(&context, &mut module, &options)
                .expect("ref drop cleanup should retain its FFI hook");
            assert!(module.as_operation().verify());
            let rendered = module.as_operation().to_string();
            assert!(rendered.contains("llvm.call @drop"), "{opt:?}:\n{rendered}");
        }
    }

    #[test]
    fn drops_dead_private_functions_when_optimizing() {
        let context = crate::context();
        // `countdown` only calls itself, so its own use keeps it out of the
        // inliner's dead-callable cleanup; symbol DCE sees that nothing
        // public reaches it.
        let source = r#"
            module {
              func.func private @countdown(%n: i32) -> i32 {
                %r = func.call @countdown(%n) : (i32) -> i32
                func.return %r : i32
              }
              func.func @answer() -> i32 {
                %0 = arith.constant 42 : i32
                func.return %0 : i32
              }
            }
        "#;
        for (opt, kept) in [(OptLevel::None, true), (OptLevel::Default, false)] {
            let mut module = Module::parse(&context, source).expect("module should parse");
            let options = LoweringOptions {
                opt,
                ..LoweringOptions::default()
            };
            run_lowering_pipeline(&context, &mut module, &options)
                .expect("pipeline should succeed");
            let rendered = module.as_operation().to_string();
            assert_eq!(
                rendered.contains("@countdown"),
                kept,
                "{opt:?}:\n{rendered}"
            );
            assert!(
                rendered.contains("llvm.func @answer"),
                "{opt:?}:\n{rendered}"
            );
        }
    }

    #[test]
    fn default_inliner_inlines_callees_with_coverage_increments() {
        let context = crate::context();
        let source = r#"
            module {
              llvm.mlir.global private constant @__profn_helper("helper") {addr_space = 0 : i32}
              func.func private @helper(%x: i32) -> i32 {
                %name = llvm.mlir.addressof @__profn_helper : !llvm.ptr
                %hash = llvm.mlir.constant(1234 : i64) : i64
                %num = llvm.mlir.constant(1 : i32) : i32
                %index = llvm.mlir.constant(0 : i32) : i32
                llvm.call_intrinsic "llvm.instrprof.increment"(%name, %hash, %num, %index)
                    : (!llvm.ptr, i64, i32, i32) -> ()
                %one = arith.constant 1 : i32
                %r = arith.addi %x, %one : i32
                func.return %r : i32
              }
              func.func @left(%x: i32) -> i32 {
                %r = func.call @helper(%x) : (i32) -> i32
                func.return %r : i32
              }
              func.func @right(%x: i32) -> i32 {
                %r = func.call @helper(%x) : (i32) -> i32
                func.return %r : i32
              }
            }
        "#;
        let mut module = Module::parse(&context, source).expect("module should parse");
        let manager = PassManager::new(&context);
        lowering_pipeline!(manager, module: sys::reussirCreateDefaultInlinerPass(););
        manager.run(&mut module).expect("inliner should succeed");
        // Both callers count for the helper, which the inliner then removes.
        let rendered = module.as_operation().to_string();
        assert!(!rendered.contains("@helper"), "{rendered}");
        assert_eq!(
            rendered
                .matches("llvm.mlir.addressof @__profn_helper")
                .count(),
            2,
            "{rendered}"
        );
    }

    #[test]
    fn lowers_sync_critical_section_through_c_api_pipeline() {
        let context = crate::context();
        let source = r#"
            module {
              func.func @read_locked(%lock: memref<!sync.rwlock<i64>>) -> i64 {
                %result = sync.rwlock.read_critical_section %lock
                    : memref<!sync.rwlock<i64>> -> i64 {
                ^bb0(%payload: memref<i64>):
                  %value = memref.load %payload[] : memref<i64>
                  sync.yield %value : i64
                }
                func.return %result : i64
              }
            }
        "#;
        let mut module = Module::parse(&context, source).expect("module should parse");

        run_lowering_pipeline(&context, &mut module, &LoweringOptions::default())
            .expect("pipeline should succeed");

        assert!(module.as_operation().verify());
        let rendered = module.as_operation().to_string();
        assert!(
            rendered.contains("llvm.func @read_locked"),
            "got:\n{rendered}"
        );
        assert!(!rendered.contains("sync."), "got:\n{rendered}");
        assert!(!rendered.contains("ptr."), "got:\n{rendered}");
    }

    #[test]
    fn lowers_rcgmp_integers_through_c_api_pipeline() {
        if !features::enabled("rcgmp") {
            return;
        }
        let context = crate::context();
        let source = r#"
            module {
              func.func @square(%x: !rcgmp.mpz) -> !rcgmp.mpz {
                rcgmp.retain %x : !rcgmp.mpz
                %r = rcgmp.muli %x, %x : !rcgmp.mpz
                func.return %r : !rcgmp.mpz
              }
            }
        "#;
        let mut module = Module::parse(&context, source).expect("module should parse");

        run_lowering_pipeline(&context, &mut module, &LoweringOptions::default())
            .expect("pipeline should succeed");

        assert!(module.as_operation().verify());
        let rendered = module.as_operation().to_string();
        assert!(
            rendered.contains("llvm.func @square(") && rendered.contains("-> !llvm.ptr"),
            "got:\n{rendered}"
        );
        assert!(rendered.contains("@rcgmp_mpz_mul"), "got:\n{rendered}");
        assert!(!rendered.contains("rcgmp."), "got:\n{rendered}");
    }

    #[test]
    fn runs_and_erases_inline_transform_schedule() {
        let context = crate::context();
        let source = r#"
            module attributes {
                reussir.inline_transform,
                transform.with_named_sequence
            } {
              func.func @answer() -> i32 attributes {reussir.transform_anchor} {
                %0 = arith.constant 42 : i32
                func.return %0 : i32
              }
              transform.named_sequence @__reussir_inline_0(
                  %target: !transform.any_op {transform.readonly}) {
                transform.annotate %target "reussir.inline_ran" : !transform.any_op
                transform.yield
              }
              transform.named_sequence @__reussir_inline_transform(
                  %module: !transform.any_op {transform.readonly}) {
                %target = transform.structured.match ops{["func.func"]}
                    attributes{reussir.transform_anchor} in %module
                    : (!transform.any_op) -> !transform.any_op
                transform.include @__reussir_inline_0 failures(propagate) (%target)
                    : (!transform.any_op) -> ()
                transform.yield
              }
            }
        "#;
        let mut module = Module::parse(&context, source).expect("module should parse");
        run_lowering_pipeline(&context, &mut module, &LoweringOptions::default())
            .expect("pipeline should succeed");
        let rendered = module.as_operation().to_string();
        assert!(rendered.contains("reussir.inline_ran"), "{rendered}");
        assert!(!rendered.contains("transform.named_sequence"), "{rendered}");
        assert!(
            !rendered.contains("transform.with_named_sequence"),
            "{rendered}"
        );
        assert!(!rendered.contains(INLINE_TRANSFORM_ATTR), "{rendered}");
    }

    // A loop-nest kernel of the shape the `kernel` anchor guarantees: by the
    // time the anchor runs, this function is untouched memref/scf/arith IR.
    const SUM_KERNEL: &str = r#"
        module {
          func.func @sum(%a: memref<4xi64>) -> i64 {
            %c0 = arith.constant 0 : index
            %c1 = arith.constant 1 : index
            %c4 = arith.constant 4 : index
            %zero = arith.constant 0 : i64
            %r = scf.for %i = %c0 to %c4 step %c1
                iter_args(%acc = %zero) -> (i64) {
              %v = memref.load %a[%i] : memref<4xi64>
              %s = arith.addi %acc, %v : i64
              scf.yield %s : i64
            }
            func.return %r : i64
          }
        }
    "#;

    // Writes `script` to an auto-cleaned file and returns the handle; the
    // preload pass reads the script from disk by path.
    fn script_file(script: &str) -> tempfile::NamedTempFile {
        use std::io::Write;
        let mut file = tempfile::Builder::new()
            .suffix(".transform.mlir")
            .tempfile()
            .expect("temp script file");
        file.write_all(script.as_bytes()).expect("write script");
        file
    }

    #[test]
    fn kernel_anchor_script_schedules_the_loop() {
        let context = crate::context();
        let mut module = Module::parse(&context, SUM_KERNEL).expect("module should parse");

        // Fully unroll the 4-trip loop at the kernel anchor.
        let script = script_file(
            r#"
            module attributes {transform.with_named_sequence} {
              transform.named_sequence @__reussir_anchor_kernel(
                  %m: !transform.any_op {transform.readonly}) {
                %loops = transform.structured.match ops{["scf.for"]} in %m
                    : (!transform.any_op) -> !transform.op<"scf.for">
                transform.loop.unroll %loops { factor = 4 } : !transform.op<"scf.for">
                transform.yield
              }
            }
            "#,
        );
        let options = LoweringOptions {
            transform_scripts: vec![(Anchor::Kernel, script.path().to_path_buf())],
            ..LoweringOptions::default()
        };
        run_lowering_pipeline(&context, &mut module, &options).expect("pipeline should succeed");

        assert!(module.as_operation().verify());
        // The unrolled (and then canonicalized) loop is straight-line code:
        // four loads and no back edge.
        let rendered = module.as_operation().to_string();
        assert_eq!(
            rendered.matches("llvm.load").count(),
            4,
            "expected the loop fully unrolled, got:\n{rendered}"
        );
        assert!(
            !rendered.contains("llvm.br"),
            "expected no loop back edge after full unroll, got:\n{rendered}"
        );
    }

    #[test]
    fn scriptless_options_add_no_transform_passes() {
        // The baseline pipeline must not observe the transform machinery at
        // all when no script is given — same behaviour as before the anchors
        // existed, kernel loop intact.
        let context = crate::context();
        let mut module = Module::parse(&context, SUM_KERNEL).expect("module should parse");
        run_lowering_pipeline(&context, &mut module, &LoweringOptions::default())
            .expect("pipeline should succeed");
        let rendered = module.as_operation().to_string();
        assert_eq!(
            rendered.matches("llvm.load").count(),
            1,
            "expected the loop untouched, got:\n{rendered}"
        );
    }

    #[test]
    fn script_missing_anchor_entry_point_fails_cleanly() {
        // A script that never defines the anchor's entry point is a pipeline
        // error (the interpreter cannot resolve `__reussir_anchor_kernel`),
        // not a silent no-op and not a crash.
        let context = crate::context();
        let mut module = Module::parse(&context, SUM_KERNEL).expect("module should parse");
        let script = script_file(
            r#"
            module attributes {transform.with_named_sequence} {
              transform.named_sequence @some_other_sequence(
                  %m: !transform.any_op {transform.readonly}) {
                transform.yield
              }
            }
            "#,
        );
        let options = LoweringOptions {
            transform_scripts: vec![(Anchor::Kernel, script.path().to_path_buf())],
            ..LoweringOptions::default()
        };
        run_lowering_pipeline(&context, &mut module, &options)
            .expect_err("missing entry point should fail the pipeline");
    }
}
