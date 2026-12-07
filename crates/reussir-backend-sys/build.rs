mod native_archive;

use std::env;
use std::path::{Path, PathBuf};

// Locates the directory holding the staged Reussir static archives
// (libReussirCAPI.a/ReussirCAPI.lib plus the MLIRReussir* and MLIRSync*
// component archives). CMake sets REUSSIR_CAPI_LIB_DIR when it drives the build;
// a direct `cargo` invocation falls back to the in-tree `build/lib` next to the
// workspace root.
fn capi_lib_dir() -> PathBuf {
    if let Ok(dir) = env::var("REUSSIR_CAPI_LIB_DIR") {
        return PathBuf::from(dir);
    }
    let manifest = PathBuf::from(env::var("CARGO_MANIFEST_DIR").unwrap());
    manifest.join("../../build/lib")
}

// Component archives the C API references: Reussir's dialect, analyses,
// Rust-to-bitcode compiler, and passes, plus the sync dialect and conversions
// used by lock-guarded cells. They are whole-archived so registrations are
// retained and so the link order among them does not matter; their MLIR/LLVM
// references resolve against mlir-sys' static MLIR/LLVM, which is emitted after
// these.
const REUSSIR_ARCHIVES: &[&str] = &[
    "MLIRReussir",
    "MLIRReussirAnalysis",
    "ReussirRustCompiler",
    "MLIRReussirTypeConverter",
    "MLIRReussirBasicOpsLowering",
    "MLIRReussirConvertToSTD",
    "MLIRReussirRegionPatterns",
    "MLIRReussirAcquireDropExpansion",
    "MLIRReussirRcDecrementExpansion",
    "MLIRReussirTokenInstantiation",
    "MLIRReussirClosureOutlining",
    "MLIRReussirConvertVectorToLLVM",
    "MLIRReussirCompilePolymorphicFFI",
    "MLIRReussirInstrumentNonlinearFFI",
    "MLIRReussirAttachNativeTarget",
    "MLIRReussirFixVectorScale",
    "MLIRReussirLegalizeVectorStorage",
    "MLIRReussirIFRTJustInTimeTransform",
    "MLIRReussirClosureBetaReduction",
    "MLIRReussirDefaultInliner",
    "MLIRReussirSCCP",
    "MLIRReussirRcCreateSink",
    "MLIRReussirRcCreateFusion",
    "MLIRReussirRcDispatchFusion",
    "MLIRReussirInferVariantTag",
    "MLIRReussirIncDecCancellation",
    "MLIRReussirTokenReuse",
    "MLIRReussirSpecialPointerTag",
    "MLIRReussirInvariantGroupAnalysis",
    "MLIRReussirUniqueCarryingRecursionAnalysis",
    "MLIRReussirSpecialization",
    "MLIRReussirBorrowSpecialization",
    "MLIRReussirPjrtDonation",
    "MLIRReussirTRMCRecursionAnalysis",
    "MLIRReussirSourceCoverage",
    // mlir-sync components referenced by Reussir's type converter,
    // ConvertToSTD pass, and ConvertToLLVM interface.
    "MLIRSync",
    "MLIRSyncTypeConverter",
    "MLIRSyncConvertSyncToSTD",
    "MLIRSyncConvertSyncToLLVM",
    // The custom LLVM passes run by the JIT codegen helper (Jit.cpp).
    "ReussirLLVMAllocationSimplicationPass",
    "ReussirLLVMLinearRecurrencePass",
];

// How an optional archive from CMake's manifest is linked.
enum LinkMode {
    // Whole-archived next to the Reussir components, like REUSSIR_ARCHIVES.
    Whole,
    // Extracted on demand, after the whole-archived components.
    Plain,
}

// Reads the optional archives that CMake enabled for this build directory: one
// `<mode> <archive>` line each. The manifest is rewritten on every configure, so
// archives of components that are now disabled are never picked up.
fn optional_archives(manifest: &Path) -> Vec<(LinkMode, String)> {
    let contents = std::fs::read_to_string(manifest)
        .expect("failed to read optional Reussir archives; rerun CMake configuration");
    contents
        .lines()
        .filter(|line| !line.is_empty())
        .map(|line| match line.split_once(' ') {
            Some(("whole", archive)) => (LinkMode::Whole, archive.to_owned()),
            Some(("plain", archive)) => (LinkMode::Plain, archive.to_owned()),
            _ => panic!("malformed line in {}: {line:?}", manifest.display()),
        })
        .collect()
}

fn main() {
    let lib_dir = capi_lib_dir();
    let optional_manifest = lib_dir.join("reussir-backend-optional-archives.txt");
    println!("cargo:rerun-if-changed=build.rs");
    println!("cargo:rerun-if-changed=native_archive.rs");
    println!("cargo:rerun-if-changed={}", optional_manifest.display());
    let optional_archives = optional_archives(&optional_manifest);
    let mut archives: Vec<&str> = std::iter::once("ReussirCAPI")
        .chain(REUSSIR_ARCHIVES.iter().copied())
        .collect();
    archives.extend(
        optional_archives
            .iter()
            .map(|(_, archive)| archive.as_str()),
    );
    for archive in &archives {
        assert!(
            native_archive::archive_exists(&lib_dir, archive),
            "missing native archive {archive} in {}",
            lib_dir.display()
        );
    }
    native_archive::track(&lib_dir, &archives)
        .expect("failed to fingerprint native Reussir archives");
    println!("cargo:rustc-link-search=native={}", lib_dir.display());

    // ReussirCAPI (dialect handle + pass factories + helpers) and the Reussir
    // component archives are linked statically into the same binary as mlir-sys'
    // static MLIR, so there is a single MLIR runtime and dialect registry. They
    // are emitted before mlir-sys' MLIR archives so their references resolve.
    println!("cargo:rustc-link-lib=static:+whole-archive=ReussirCAPI");
    for archive in REUSSIR_ARCHIVES {
        println!("cargo:rustc-link-lib=static:+whole-archive={archive}");
    }
    for (mode, archive) in &optional_archives {
        if let LinkMode::Whole = mode {
            println!("cargo:rustc-link-lib=static:+whole-archive={archive}");
        }
    }
    // Plain archives, such as OpenXLA's support archive with the target-array
    // layout and sharding helpers, use ordinary archive extraction:
    // whole-archiving it would also pull in unrelated IFRT tools and serializer
    // registrations. Its MLIR/LLVM
    // references resolve against the same mlir-sys libraries as the core code.
    // Keep these archives outside the rlib so rustc places them after the
    // whole-archived Reussir components. Bundling them moves them ahead of
    // their callers, which leaves unresolved symbols with GNU BFD.
    for (mode, archive) in &optional_archives {
        if let LinkMode::Plain = mode {
            println!("cargo:rustc-link-lib=static:-bundle={archive}");
        }
    }

    // Cargo does not track the contents of native static libraries, so without
    // this it keeps reusing a binary linked against an out-of-date archive when
    // only the C++ side (libReussirCAPI.a / the component archives) is rebuilt.
    // Declaring each archive as a build input makes Cargo request a relink when
    // it changes; the fingerprint above makes that request miss compiler caches.
    println!("cargo:rerun-if-env-changed=REUSSIR_CAPI_LIB_DIR");
}
