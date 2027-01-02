//! Raw FFI bindings to the Reussir C API.
//!
//! This crate exposes the C entry points provided by `libReussirCAPI` together
//! with a re-export of [`mlir_sys`], the raw MLIR C API the bindings are built
//! on. Safe wrappers live in the `reussir-backend` crate; everything here is
//! `unsafe` and mirrors the C signatures one-to-one.

#![allow(non_snake_case)]

pub use mlir_sys;
// The C++ Rust compiler helper calls these symbols. Link the rlib here rather
// than embedding a second Rust standard library through the C++ staticlib.
use reussir_polyffi_cache as _;

use core::ffi::{c_char, c_int};

use mlir_sys::{
    MlirAttribute, MlirContext, MlirDialectHandle, MlirDialectRegistry, MlirModule, MlirPass,
    MlirStringRef, MlirType,
};

//==-- Reussir type enums --==//
//
// These mirror the dialect's `I32EnumAttr` definitions one-to-one. They are
// passed by value to the type constructors below. `#[repr(C)]` gives them the C
// `int` representation the C API expects.

/// Reference/record capability. Mirrors `reussir::Capability`.
#[repr(C)]
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ReussirCapability {
    Unspecified = 0,
    Value = 1,
    Shared = 2,
    Flex = 3,
    Rigid = 4,
    Field = 5,
    Regional = 6,
}

/// The flags of a `ptr.ptr_add`. Mirrors `mlir::ptr::PtrAddFlags`.
#[repr(C)]
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ReussirPtrAddFlags {
    None = 0,
    Nusw = 1,
    Nuw = 2,
    Inbounds = 3,
}

/// How a `vector.reduction` combines lanes. Mirrors
/// `mlir::vector::CombiningKind`.
#[repr(C)]
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ReussirVectorCombiningKind {
    Add = 0,
    Mul = 1,
    MinUI = 2,
    MinSI = 3,
    MinNumF = 4,
    MaxUI = 5,
    MaxSI = 6,
    MaxNumF = 7,
    And = 8,
    Or = 9,
    Xor = 10,
    MinimumF = 11,
    MaximumF = 12,
}

/// Reference-count atomicity. Mirrors `reussir::AtomicKind`.
#[repr(C)]
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ReussirAtomicKind {
    Normal = 0,
    Atomic = 1,
}

/// Cell payload storage strategy. Mirrors `reussir::CellKind`.
#[repr(C)]
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ReussirCellKind {
    Plain = 0,
    Exclusive = 1,
    Atomic = 2,
    Mutex = 3,
    Flatlock = 4,
    Rwlock = 5,
}

/// Record flavour. Mirrors `reussir::RecordKind`.
#[repr(C)]
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ReussirRecordKind {
    Compound = 0,
    Variant = 1,
}

/// String lifetime scope. Mirrors `reussir::LifeScope`.
#[repr(C)]
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ReussirLifeScope {
    Global = 0,
    Local = 1,
}

// Opaque LLVM-C handles used by the bitcode-gathering helper. The next stage of
// the port wires in `llvm-sys`; until then these are declared as opaque pointers
// so the C API surface is complete and linkable, matching `llvm-c/Types.h`.
#[repr(C)]
pub struct LlvmOpaqueModule {
    _private: [u8; 0],
}
#[repr(C)]
pub struct LlvmOpaqueContext {
    _private: [u8; 0],
}
#[repr(C)]
pub struct LlvmOpaqueMemoryBuffer {
    _private: [u8; 0],
}
/// Mirrors `LLVMModuleRef`.
pub type LLVMModuleRef = *mut LlvmOpaqueModule;

/// Mirrors `LLVMTargetMachineRef`.
#[repr(C)]
pub struct LlvmOpaqueTargetMachine {
    _private: [u8; 0],
}

pub type LLVMTargetMachineRef = *mut LlvmOpaqueTargetMachine;
/// Mirrors `LLVMContextRef`.
pub type LLVMContextRef = *mut LlvmOpaqueContext;
/// Mirrors `LLVMMemoryBufferRef`.
pub type LLVMMemoryBufferRef = *mut LlvmOpaqueMemoryBuffer;

/// Mirrors `ReussirSharedPolyffiCache`.
#[repr(C)]
pub struct ReussirSharedPolyffiCache {
    _private: [u8; 0],
}

/// One optional compiler feature. Mirrors `ReussirFeature`; the strings are
/// static and NUL-terminated.
#[repr(C)]
#[derive(Clone, Copy, Debug)]
pub struct ReussirFeature {
    pub name: *const c_char,
    pub description: *const c_char,
    pub enabled: bool,
}

/// SanitizerCoverage granularity, mirroring `ReussirSanCovType`.
#[repr(C)]
#[derive(Clone, Copy, Debug, PartialEq, Eq, Default)]
pub enum ReussirSanCovType {
    #[default]
    None = 0,
    Function = 1,
    BB = 2,
    Edge = 3,
}

/// SanitizerCoverage instrumentation options, mirroring `ReussirSanCovOptions`.
#[repr(C)]
#[derive(Clone, Copy, Debug, PartialEq, Eq, Default)]
pub struct ReussirSanCovOptions {
    pub coverage_type: ReussirSanCovType,
    pub indirect_calls: c_int,
    pub trace_bb: c_int,
    pub trace_cmp: c_int,
    pub trace_div: c_int,
    pub trace_gep: c_int,
    pub use_8bit_counters: c_int,
    pub trace_pc: c_int,
    pub trace_pc_guard: c_int,
    pub inline_8bit_counters: c_int,
    pub inline_bool_flag: c_int,
    pub pc_table: c_int,
    pub no_prune: c_int,
    pub stack_depth: c_int,
    pub trace_loads: c_int,
    pub trace_stores: c_int,
    pub collect_control_flow: c_int,
}

unsafe extern "C" {
    //==-- Optional features --==//

    /// Returns the number of optional features, enabled or not.
    pub fn reussirFeatureCount() -> usize;

    /// Returns the feature at `index`, which must be below
    /// `reussirFeatureCount()`.
    pub fn reussirFeatureGet(index: usize) -> ReussirFeature;

    //==-- Dialect registration --==//

    /// Returns the dialect handle for the Reussir dialect. The handle can be
    /// inserted into a dialect registry or registered into a context.
    pub fn mlirGetDialectHandle__reussir__() -> MlirDialectHandle;

    /// Registers the Reussir dialect together with every upstream dialect,
    /// extension and LLVM/builtin translation it relies on into `context`, then
    /// loads all available dialects.
    pub fn reussirRegisterAllDialects(context: MlirContext);

    /// Populates a dialect registry with the Reussir dialect and everything the
    /// backend pipeline depends on. Build a context from the registry so dialect
    /// extensions are applied as dialects load.
    pub fn reussirPopulateRegistry(registry: MlirDialectRegistry);

    //==-- Reussir passes --==//

    pub fn reussirCreatePjrtDonationPass(infer_donation: bool) -> MlirPass;
    pub fn reussirCreateUniqueCarryingRecursionAnalysisPass() -> MlirPass;
    pub fn reussirCreateBorrowSpecializationPass() -> MlirPass;
    pub fn reussirCreateTokenInstantiationPass(acceptors: bool, producers: bool) -> MlirPass;
    pub fn reussirCreateClosureOutliningPass() -> MlirPass;
    pub fn reussirCreateRegionPatternsPass(drop_order: MlirStringRef) -> MlirPass;
    pub fn reussirCreateIncDecCancellationPass() -> MlirPass;
    pub fn reussirCreateRcDecrementExpansionPass(drop_order: MlirStringRef) -> MlirPass;
    pub fn reussirCreateInferVariantTagPass() -> MlirPass;
    pub fn reussirCreateConvertToSTDPass(expand_arrays: bool) -> MlirPass;
    pub fn reussirCreateRcCreateSinkPass() -> MlirPass;

    /// Encodes nullary variants of shared rc-boxed enums as tagged pointer
    /// immediates (top byte = tag + 1) and stamps the module so the LLVM
    /// lowering steers refcount stores away from the dummy boxes. Only added
    /// when the scheme is enabled; `arch_independent` selects the encoding:
    /// false = `tbi` (top-byte tag, aarch64), true = `immortal` (plain dummy
    /// address with an immortal refcount, any target).
    pub fn reussirCreateSpecialPointerTagPass(arch_independent: bool) -> MlirPass;
    pub fn reussirCreateClosureBetaReductionPass() -> MlirPass;
    pub fn reussirCreateRcDispatchFusionPass() -> MlirPass;
    pub fn reussirCreatePartialMovePass() -> MlirPass;
    pub fn reussirCreateRcCreateFusionPass() -> MlirPass;
    pub fn reussirCreateTRMCRecursionAnalysisPass() -> MlirPass;
    pub fn reussirCreateCompilePolymorphicFFIPass(optimized: bool) -> MlirPass;
    pub fn reussirCreateInstrumentNonlinearFFIPass() -> MlirPass;
    pub fn reussirCreateInvariantGroupAnalysisPass() -> MlirPass;
    pub fn reussirCreateBasicOpsLoweringPass(closure_wpd: bool, swizzle_lanes: u32) -> MlirPass;
    pub fn reussirCreateIFRTJustInTimeTransformPass() -> MlirPass;
    pub fn reussirCreatePreparePjrtPass(optimize_kernels: bool) -> MlirPass;
    pub fn reussirCreateDebugInfoConversionPass() -> MlirPass;
    pub fn reussirCreateAcquireDropExpansionPass(
        expand_decrement: bool,
        outline_record: bool,
        tail_recursive_drops: bool,
        drop_order: MlirStringRef,
    ) -> MlirPass;
    pub fn reussirCreateTokenReusePass(reuse_across_call: bool, emit_remarks: bool) -> MlirPass;

    /// Adds source-based coverage counters and the `reussir.coverage.map`
    /// attribute to each function. Run it on frontend IR, before inlining.
    pub fn reussirCreateInstrumentCoveragePass() -> MlirPass;
    /// Writes the `reussir.coverage.map` attributes as the LLVM coverage
    /// mapping globals. Run it immediately after the instrumentation pass.
    pub fn reussirCreateEmitCoverageMappingPass() -> MlirPass;
    /// Lists in `__llvm_coverage_names` each `__profn_` global that no
    /// increment uses. Run it after the last pass that can remove functions.
    pub fn reussirCreateEmitCoverageUnusedNamesPass() -> MlirPass;

    //==-- Upstream passes used by the pipeline --==//

    pub fn reussirCreateDefaultInlinerPass() -> MlirPass;

    /// Attaches a stderr per-pass progress logger (`[mlir-pass] begin/end`
    /// lines) to the pass manager, for locating a wedged pass from a captured
    /// log alone. Diagnostic/verbose runs only.
    pub fn reussirPassManagerAttachPhaseLogger(pm: mlir_sys::MlirPassManager);

    /// The upstream transform-dialect interpreter, applying the transform
    /// named sequence `entry_point` to the payload module. The entry point is
    /// resolved first in the payload module itself, then in the context's
    /// transform library (populated by the preload pass below); the pass
    /// fails if it is found in neither.
    pub fn reussirCreateTransformInterpreterPass(entry_point: MlirStringRef) -> MlirPass;

    /// The upstream transform-library preload pass: parses each of the
    /// `n_paths` script files in `paths` and merges its transform named
    /// sequences into the context-wide transform library consulted by the
    /// interpreter. Merging reports a symbol clash, so distinct scripts must
    /// use distinct entry points (one script per anchor).
    pub fn reussirCreateTransformPreloadLibraryPass(
        paths: *const MlirStringRef,
        n_paths: isize,
    ) -> MlirPass;
    pub fn reussirCreateCanonicalizerPass() -> MlirPass;
    pub fn reussirCreateSCCPPass() -> MlirPass;
    pub fn reussirCreateLoopInvariantCodeMotionPass() -> MlirPass;
    pub fn reussirCreateCSEPass() -> MlirPass;
    pub fn reussirCreateSymbolDCEPass() -> MlirPass;
    pub fn reussirCreateControlFlowSinkPass() -> MlirPass;
    pub fn reussirCreateSCFToControlFlowPass() -> MlirPass;
    pub fn reussirCreateConvertRCGMPToSCFPass() -> MlirPass;
    pub fn reussirCreateExpandStridedMetadataPass() -> MlirPass;
    pub fn reussirCreateLowerAffinePass() -> MlirPass;
    pub fn reussirCreateConvertVectorToLLVMPass(arm_sve: bool) -> MlirPass;
    pub fn reussirCreateFixVectorScalePass(scale: u32) -> MlirPass;
    pub fn reussirCreateArmSVELegalizeVectorStoragePass() -> MlirPass;
    pub fn reussirCreateConvertToLLVMPass() -> MlirPass;
    pub fn reussirCreateReconcileUnrealizedCastsPass() -> MlirPass;

    //==-- Standalone helpers --==//

    /// Installs the token-reuse JSON remark streamer on `context`. The report
    /// is finalized when the context is destroyed. Returns false when the
    /// output cannot be opened or the context already owns a remark engine.
    pub fn reussirContextEnableTokenReuseRemarks(
        context: MlirContext,
        output_path: MlirStringRef,
    ) -> bool;

    /// Collect one report for all units. The last context writes the report.
    pub fn reussirContextsEnableTokenReuseRemarks(
        contexts: *const MlirContext,
        count: usize,
        output_path: MlirStringRef,
    ) -> bool;

    /// The store of compiled foreign code for all modules of one compilation.
    /// The first module that needs it opens it. Several threads can use it at
    /// the same time. Destroy it after the last use.
    pub fn reussirSharedPolyffiCacheCreate() -> *mut ReussirSharedPolyffiCache;
    pub fn reussirSharedPolyffiCacheDestroy(cache: *mut ReussirSharedPolyffiCache);

    /// Monomorphizes and compiles polymorphic FFI operations in the module.
    /// Returns true on success. `rust_path` and the `lib_dirs` array (of
    /// `n_lib_dirs` entries) name the rustc executable and the Rust package
    /// search directories explicitly; `target_triple` is passed to
    /// `rustc --target` when non-empty. Pass an empty string ref / an empty
    /// array to fall back to the `REUSSIR_RUSTC` / `REUSSIR_RUSTC_DEPS`
    /// environment variables and the built-in probe list. A null `cache` opens
    /// a store for this call only.
    pub fn reussirCompilePolymorphicFFI(
        module: MlirModule,
        optimized: bool,
        rust_path: MlirStringRef,
        lib_dirs: *const MlirStringRef,
        n_lib_dirs: isize,
        target_triple: MlirStringRef,
        cache: *mut ReussirSharedPolyffiCache,
    ) -> bool;

    /// Gathers the LLVM bitcode modules attached to compiled operations into a
    /// single LLVM module owned by `context`. Returns null on failure; otherwise
    /// the caller owns the returned module.
    ///
    /// `data_layout` and `target_triple` are stamped on the gathered module:
    /// they describe the machine it is destined for, and the triple also
    /// settles the spelling rustc's bitcode arrives with (which need not be
    /// LLVM's normalization of the same target name). An empty triple leaves
    /// what was parsed.
    pub fn reussirGatherCompiledModules(
        module: MlirModule,
        context: LLVMContextRef,
        data_layout: *const c_char,
        target_triple: *const c_char,
    ) -> LLVMModuleRef;

    /// Rewrites the `{ tag, payload-union }` debug type emitted for each enum
    /// into a real DWARF `DW_TAG_variant_part`, so a debugger shows only the
    /// active case. Operates in place; a no-op when `module` has no debug info.
    pub fn reussirFixupVariantDebugInfo(module: LLVMModuleRef);

    /// Qualifies compiler-owned foreign symbols after Rust bitcode is linked.
    pub fn reussirQualifyFfiSymbols(module: MlirModule, linked: LLVMModuleRef);

    /// On COFF targets, attaches a `comdat any` (keyed by the symbol's own
    /// name, as COFF requires) to every function and global variable defined
    /// with weak-for-linker linkage (`weak`/`weak_odr`/`linkonce`/
    /// `linkonce_odr`) that does not already carry one — COFF has no weak
    /// symbol binding, so without a COMDAT section identical ODR definitions
    /// in two objects fail the link. Run on the final module, after every
    /// definition exists. A no-op for every other object format.
    pub fn reussirAttachCoffComdats(module: LLVMModuleRef);

    /// Stamps `module` with the target's layout facts before the lowering
    /// pipeline runs: the `llvm.data_layout` string, the `llvm.target_triple`,
    /// and the translated `dlti.dl_spec` that MLIR `DataLayout` queries read
    /// (without it MLIR falls back to conservative defaults, understating
    /// sizes and alignments). Returns false if `data_layout` does not parse.
    pub fn reussirModuleAttachTargetSpec(
        module: MlirModule,
        data_layout: *const c_char,
        triple: *const c_char,
    ) -> bool;

    /// Sets whether compound record members are laid out in packed physical
    /// order (descending storage alignment) rather than declaration order. On
    /// by default. A whole-compilation layout contract held on the
    /// context-loaded Reussir dialect; set it once before the lowering pipeline
    /// computes any layout.
    pub fn reussirContextSetPackRecordMembers(context: MlirContext, enable: bool);

    //==-- LLVM-side codegen helpers (Jit.h) --==//

    /// Registers native code-generation defaults before target construction.
    pub fn reussirInitializeCodeGenPasses();

    /// Whether the subtarget of `machine` has the feature `feature`, by the
    /// feature string or by what the CPU of the machine implies.
    pub fn reussirTargetMachineHasFeature(
        machine: LLVMTargetMachineRef,
        feature: *const c_char,
    ) -> bool;

    /// The width in bits of the register that the target of `machine`
    /// prefers for a fixed vector; zero when it has no vector register.
    pub fn reussirTargetMachineVectorRegisterBits(machine: LLVMTargetMachineRef) -> u32;

    /// Runs the Reussir LLVM optimization pipeline on `module` in place at the
    /// requested level (a no-op for `None`/`Tpde`). `opt` mirrors the backend's
    /// `ReussirOptOption`/`ReussirJitOptLevel` C enum; `lto` mirrors
    /// `ReussirLtoMode` and picks the per-module pipeline (0) or an LTO
    /// pre-link pipeline (1 = thin, 2 = fat).
    pub fn reussirRunBackendLLVMPipeline(
        module: LLVMModuleRef,
        opt: c_int,
        machine: LLVMTargetMachineRef,
        lto: c_int,
    );

    //==-- SanitizerCoverage and fuzzing instrumentation (SanCov.h) --==//

    /// Stamps `optforfuzzing` and `no-builtin-*` string/memory comparison
    /// attributes onto every function definition in `module` (call before
    /// `reussirRunBackendLLVMPipeline`).
    pub fn reussirPrepareModuleForFuzzing(module: LLVMModuleRef);
    pub fn reussirPrepareCoverage(module: MlirModule);
    pub fn reussirPrepareCoverageLLVM(
        module: LLVMModuleRef,
        includes: *const MlirStringRef,
        include_count: usize,
        excludes: *const MlirStringRef,
        exclude_count: usize,
        explicit_scopes: c_int,
    ) -> c_int;

    /// Runs LLVM's `SanitizerCoveragePass` over `module` with `options` (call
    /// after `reussirRunBackendLLVMPipeline`).
    pub fn reussirRunSanitizerCoveragePass(
        module: LLVMModuleRef,
        machine: LLVMTargetMachineRef,
        options: *const ReussirSanCovOptions,
    );

    //==-- Source-based code coverage (SourceCoverage.h) --==//

    /// Runs LLVM's `InstrProfilingLoweringPass` over `module` (call before
    /// `reussirRunBackendLLVMPipeline`).
    pub fn reussirRunInstrProfilingLoweringPass(module: LLVMModuleRef);

    //==-- Artifact packaging (Artifact.h) --==//

    /// Writes `module` to `path` as LLVM bitcode for the given LTO mode
    /// (1 = thin, which attaches the module summary index; 2 = fat). Returns
    /// null on success, else an error message to free with
    /// `LLVMDisposeMessage`.
    pub fn reussirWriteLtoBitcode(
        module: LLVMModuleRef,
        path: *const c_char,
        mode: c_int,
    ) -> *mut c_char;

    /// Writes an archive at `path` over `count` member files, with a symbol
    /// table covering native objects and bitcode alike. `triple` selects the
    /// archive flavor (null = host default). Returns null on success, else an
    /// error message to free with `LLVMDisposeMessage`.
    pub fn reussirWriteArchive(
        path: *const c_char,
        members: *const *const c_char,
        count: usize,
        triple: *const c_char,
    ) -> *mut c_char;

    /// Compiles `module` to an ELF object with TPDE after stamping the given data
    /// layout and triple on it. Returns null if TPDE is unavailable or
    /// compilation fails; otherwise the caller owns the returned memory buffer.
    pub fn reussirTpdeCompileToObject(
        module: LLVMModuleRef,
        data_layout: *const c_char,
        triple: *const c_char,
    ) -> LLVMMemoryBufferRef;

    //==-- Reussir type constructors --==//
    //
    // The dialect types use custom printers/parsers, so the generic MLIR C API
    // cannot build them; each constructor wraps the type's C++ `get` builder.

    pub fn reussirRawPtrTypeGet(element_type: MlirType) -> MlirType;
    pub fn reussirGenericPtrTypeGet(context: MlirContext) -> MlirType;
    pub fn reussirMemRefTypeInGenericSpace(memref: MlirType) -> MlirType;
    pub fn reussirVectorTypeGet(
        element: MlirType,
        rank: isize,
        extents: *const i64,
        scalable: bool,
    ) -> MlirType;
    pub fn reussirStablehloTokenTypeGet(context: MlirContext) -> MlirType;
    pub fn reussirRcgmpMpzTypeGet(context: MlirContext, atomic: bool) -> MlirType;
    pub fn reussirStablehloFutureTypeGet(
        context: MlirContext,
        n: isize,
        payloads: *const MlirType,
    ) -> MlirType;
    pub fn reussirTokenTypeGet(context: MlirContext, align: usize, size: usize) -> MlirType;
    pub fn reussirRegionTypeGet(context: MlirContext) -> MlirType;
    pub fn reussirRcTypeGet(
        element_type: MlirType,
        capability: ReussirCapability,
        atomic_kind: ReussirAtomicKind,
    ) -> MlirType;
    pub fn reussirNullableTypeGet(pointer_type: MlirType) -> MlirType;
    pub fn reussirCellTypeGet(element_type: MlirType, exclusive: bool) -> MlirType;
    pub fn reussirCellTypeGetWithKind(element_type: MlirType, kind: ReussirCellKind) -> MlirType;
    pub fn reussirRefTypeGet(
        element_type: MlirType,
        capability: ReussirCapability,
        atomic_kind: ReussirAtomicKind,
    ) -> MlirType;
    pub fn reussirHoleTypeGet(element_type: MlirType) -> MlirType;
    pub fn reussirRcBoxTypeGet(element_type: MlirType, regional: bool) -> MlirType;
    pub fn reussirClosureTypeGet(
        context: MlirContext,
        n_inputs: isize,
        input_types: *const MlirType,
        output_type: MlirType,
    ) -> MlirType;
    pub fn reussirClosureBoxTypeGet(
        context: MlirContext,
        n_payloads: isize,
        payload_types: *const MlirType,
    ) -> MlirType;
    pub fn reussirArrayTypeGetWithTarget(
        n_dims: isize,
        shape: *const i64,
        element_type: MlirType,
        target: MlirAttribute,
    ) -> MlirType;
    pub fn reussirArrayTypeGetIfrtType(array: MlirType) -> MlirType;
    pub fn reussirIfrtArrayGetDevices(array: MlirType) -> MlirAttribute;
    pub fn reussirIfrtArrayGetHloSharding(array: MlirType) -> MlirAttribute;
    pub fn reussirIfrtArrayRequiresGlobalExtents(array: MlirType) -> bool;
    pub fn reussirArrayTypeGet(
        n_dims: isize,
        shape: *const i64,
        element_type: MlirType,
    ) -> MlirType;
    pub fn reussirFFIObjectTypeGet(
        context: MlirContext,
        ffi_name: MlirAttribute,
        cleanup_hook: MlirAttribute,
    ) -> MlirType;
    pub fn reussirStrTypeGet(context: MlirContext, life_scope: ReussirLifeScope) -> MlirType;
    pub fn reussirConstSeqTypeGet(element_type: MlirType) -> MlirType;

    pub fn reussirRecordTypeGetComplete(
        context: MlirContext,
        n_members: isize,
        members: *const MlirType,
        member_is_field: *const bool,
        name: MlirAttribute,
        kind: ReussirRecordKind,
        default_capability: ReussirCapability,
        fixed: bool,
    ) -> MlirType;
    pub fn reussirRecordTypeGetIncomplete(
        context: MlirContext,
        name: MlirAttribute,
        kind: ReussirRecordKind,
    ) -> MlirType;
    pub fn reussirRecordTypeComplete(
        record: MlirType,
        n_members: isize,
        members: *const MlirType,
        member_is_field: *const bool,
        default_capability: ReussirCapability,
        fixed: bool,
    );
    pub fn reussirRecordTypeIsComplete(record: MlirType) -> bool;

    //==-- Reussir debug-info attribute constructors --==//
    //
    // The debug-info attributes describe a value's debug type/variable for the
    // debug-info conversion pass; their custom storage cannot be built through
    // the generic MLIR C API, so each constructor wraps the attribute's C++
    // `get` builder.

    pub fn reussirDBGIntTypeAttrGet(
        context: MlirContext,
        inner_type: MlirType,
        is_signed: bool,
        dbg_name: MlirAttribute,
    ) -> MlirAttribute;
    pub fn reussirDBGFPTypeAttrGet(
        context: MlirContext,
        inner_type: MlirType,
        dbg_name: MlirAttribute,
    ) -> MlirAttribute;
    pub fn reussirDBGRecordMemberAttrGet(
        context: MlirContext,
        name: MlirAttribute,
        type_attr: MlirAttribute,
    ) -> MlirAttribute;
    pub fn reussirDBGRecordTypeAttrGet(
        context: MlirContext,
        n_members: isize,
        members: *const MlirAttribute,
        is_variant: bool,
        underlying_type: MlirType,
        dbg_name: MlirAttribute,
    ) -> MlirAttribute;
    pub fn reussirDBGSubprogramAttrGet(
        context: MlirContext,
        raw_name: MlirAttribute,
        n_type_params: isize,
        type_params: *const MlirAttribute,
        declaration: mlir_sys::MlirLocation,
    ) -> MlirAttribute;
    pub fn reussirDBGBoxedTypeAttrGet(
        context: MlirContext,
        dbg_type: MlirAttribute,
        regional: bool,
    ) -> MlirAttribute;
    pub fn reussirDBGLocalVarAttrGet(
        context: MlirContext,
        dbg_type: MlirAttribute,
        var_name: MlirAttribute,
    ) -> MlirAttribute;
    pub fn reussirDBGFuncArgAttrGet(
        context: MlirContext,
        dbg_type: MlirAttribute,
        arg_name: MlirAttribute,
        arg_index: core::ffi::c_uint,
    ) -> MlirAttribute;

    /// Set an operation's location (`mlir-sys` does not bind
    /// `mlirOperationSetLocation`). Used to attach a fused debug location to a
    /// local variable's defining op.
    pub fn reussirOperationSetLocation(
        op: mlir_sys::MlirOperation,
        location: mlir_sys::MlirLocation,
    );

    /// Set the access flags of a `ptr.load` or `ptr.store`, which are
    /// operation properties. A zero `alignment` leaves it unset. Returns
    /// false if the operation cannot take the flags.
    pub fn reussirPtrAccessSetFlags(
        op: mlir_sys::MlirOperation,
        is_volatile: bool,
        is_non_temporal: bool,
        is_invariant: bool,
        is_invariant_group: bool,
        alignment: u64,
    ) -> bool;

    /// `#vector.kind<...>`, the `kind` attribute of a `vector.reduction`.
    pub fn reussirVectorCombiningKindAttrGet(
        context: mlir_sys::MlirContext,
        kind: ReussirVectorCombiningKind,
    ) -> mlir_sys::MlirAttribute;

    /// Set the flags of a `ptr.ptr_add`, an operation property. Returns
    /// false if the operation is not a `ptr.ptr_add`.
    pub fn reussirPtrAddSetFlags(op: mlir_sys::MlirOperation, flags: ReussirPtrAddFlags) -> bool;
}
