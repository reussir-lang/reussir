//! The `rrc` command line: the [`Cli`] surface, the resolution of entry and
//! exit stages from flags and extensions, the small flag parsers, and the
//! input/output plumbing shared by every text stage.

use std::num::NonZeroUsize;
use std::path::{Path, PathBuf};

use palc::Parser;
use reussir_backend::pipeline::{Anchor, OptLevel};
use reussir_codegen::source::{FileId, SourceCache};
use reussir_core::drop_order::DropOrder;
use reussir_core::ir_binary::is_binary;

use super::stage::{
    FallbackVscale, IrFormat, Lto, RuntimeLinkage, SanitizerCli, Stage, VariantEncoding,
};
use crate::RelocMode;
use crate::ir_file::{Content, Decompressor, is_compressed};

/// When diagnostics and tracing should carry ANSI styling.
#[derive(Clone, Copy, PartialEq, Eq, palc::ValueEnum)]
pub(crate) enum ColorChoice {
    /// Color only when stderr is a terminal.
    Auto,
    /// Always emit ANSI color codes, including through a pipe.
    Always,
    /// Never emit ANSI color codes.
    Never,
}

impl ColorChoice {
    fn enabled(self, terminal: bool) -> bool {
        match self {
            ColorChoice::Auto => terminal,
            ColorChoice::Always => true,
            ColorChoice::Never => false,
        }
    }
}

/// Reussir compiler driver.
#[derive(Parser)]
#[command(name = "rrc", version)]
pub(crate) struct Cli {
    /// Input file (`-` reads Reussir source from stdin). With
    /// `--package-name`, the input file is the package's crate root; omitted
    /// with `--package-root`.
    pub(crate) input: Option<PathBuf>,

    /// Compile a whole package rooted at this directory: `lib.rr` is the
    /// crate root and `mod` declarations discover the other files. Requires
    /// `--package-name`; replaces the input file.
    #[arg(long = "package-root")]
    pub(crate) package_root: Option<PathBuf>,

    /// The package's name — the first segment of every item's module path
    /// (and of its mangled symbols). With an input file, that file becomes
    /// the package's crate root and its `mod` declarations discover sibling
    /// files; without one, `--package-root` names the root directory. `core`
    /// is reserved for the built-in core package.
    #[arg(long = "package-name")]
    pub(crate) package_name: Option<String>,

    /// Compile a built-in package (`core` or `std`) itself: lifts the
    /// reservation on its name and elaborates it with every optional feature.
    /// Passed by `rene` when it builds the bundled libraries; not for user
    /// packages.
    #[arg(long = "builtin", default_value_t = false)]
    pub(crate) builtin: bool,

    /// Instead of compiling, describe the package's source graph — `lib.rr`
    /// plus everything reachable through `mod` declarations — as JSON:
    /// `{"package": …, "files": [{"path": …, "module": […]}]}`, with files in
    /// discovery order and paths canonical. Requires package mode; the JSON
    /// goes to `-o` (stdout by default).
    #[arg(long = "scan-deps")]
    pub(crate) scan_deps: bool,

    /// Output file (`-` writes a `hir`, `rri`, `mir`, `mlir` or `mlir-llvm`
    /// output to stdout). The target stage is inferred from its extension
    /// unless `--emit` is given. Required except with `--scan-deps`.
    #[arg(short = 'o', long)]
    pub(crate) output: Option<PathBuf>,

    /// Stage to emit: `hir`, `mir`, `mlir`, `mlir-llvm`, `llvm-ir`, `asm`,
    /// `obj`, `staticlib`, `dynlib`, or `executable`. Defaults to the output
    /// extension (else `obj`).
    #[arg(short = 't', long = "emit")]
    pub(crate) emit: Option<Stage>,

    /// How to write a `hir`, `rri` or `mir` output: `binary` (the default),
    /// which is small and loads fast, or `text`, to read or compare the
    /// content. An output name that ends in `.zst` gives a file that is also
    /// compressed with Zstandard. An input or an `--extern` can have each of
    /// these forms; the content shows which one. A binary `rri` loads only in
    /// the compiler that wrote it.
    #[arg(long = "ir-format", value_enum)]
    pub(crate) ir_format: Option<IrFormat>,

    /// Build with link-time optimization: `none` (the default) emits finished
    /// native objects, while `thin` and `fat` emit LLVM bitcode built by the
    /// matching LTO pre-link pipeline, so the linker optimizes across every
    /// codegen unit. For `staticlib` the bitcode is archived for the
    /// consumer's linker; for `dynlib` and `executable` the driver's own link
    /// step hands it to the linker, which must carry the LTO plugin.
    #[arg(long = "lto", value_enum, default_value_t = Lto::None)]
    pub(crate) lto: Lto,

    /// How a linked target carries the Reussir runtime: `static` (the
    /// default) bundles the runtime archive into the product; `dynamic` links
    /// the shared runtime library, which must then be found at load time.
    /// Applies to `--emit executable` and `--emit dynlib`.
    #[arg(long = "runtime-linkage", value_enum)]
    pub(crate) runtime_linkage: Option<RuntimeLinkage>,

    /// The linker rustc drives for the link step, passed as `-C linker=`.
    /// Useful where rustc's own discovery resolves the wrong tool — a vcvars
    /// shell whose PATH carries a coreutils `link` ahead of MSVC's. Applies
    /// to `--emit executable` and `--emit dynlib`.
    #[arg(long = "linker", value_name = "PATH")]
    pub(crate) linker: Option<PathBuf>,

    /// A dependency's static library, joined into the link by path (after
    /// this compilation's own members): the archive the declared symbols of
    /// a package loaded via `--extern` resolve against. Repeatable, in
    /// dependency order.
    #[arg(long = "link-lib", value_name = "PATH")]
    pub(crate) link_libs: Vec<PathBuf>,

    /// Extra argument for the link step, passed through as `-C link-arg=`
    /// (repeatable; appended after the driver's own link inputs). Applies to
    /// `--emit executable` and `--emit dynlib`.
    #[arg(long = "link-arg", value_name = "ARG")]
    pub(crate) link_arg: Vec<String>,

    /// Treat the input as this stage instead of inferring from its extension:
    /// `rr`, `hir`, `mir`, `mlir`, or `llvm-ir`.
    #[arg(short = 'x', long = "from")]
    pub(crate) from: Option<Stage>,

    /// Optimization level: `none`, `default`, `aggressive`, or `size`.
    #[arg(short = 'O', long = "opt", default_value = "default")]
    pub(crate) opt: String,

    /// Relocation model: `default`, `pic`, `static`, or `dynamic-no-pic`.
    /// `default` is the target's default, except for `executable` and
    /// `dynlib`, which default to `pic`: on ELF targets, their link step
    /// makes a position-independent executable or a shared object.
    #[arg(long = "relocation-mode", default_value = "default")]
    pub(crate) relocation_mode: String,

    /// Target triple to compile for. Defaults to the native host.
    #[arg(long = "target-triple")]
    pub(crate) target_triple: Option<String>,

    /// Target CPU. Defaults to the native host CPU (generic for a custom triple).
    #[arg(long = "target-cpu")]
    pub(crate) target_cpu: Option<String>,

    /// Target features. Defaults to the native host features; for a custom
    /// triple, to whatever that triple implies on its own (a threaded wasm
    /// target implies `+atomics,+bulk-memory,+mutable-globals` — without
    /// them its atomic reference counts would be compiled as plain loads and
    /// stores) and nothing else. What is given here is applied *after* the
    /// implied set, so it can countermand it: `--target-features=-atomics`.
    #[arg(long = "target-features")]
    pub(crate) target_features: Option<String>,

    /// The scale of scalable vectors on a target without them (anything but
    /// AArch64 with SVE and RISC-V with the vector extension), where
    /// `Simd<[u8; [16]]>` is compiled as a fixed vector of 16 times this many
    /// lanes. `auto` takes the scale at which that vector is one vector
    /// register of the target: 1 for a register of 128 bits, 2 for 256 bits,
    /// 4 for 512 bits. Every package linked into one program must use the
    /// same scale: a scalable vector in a signature has that size. With
    /// `auto`, that means the same target CPU and features.
    #[arg(
        long = "fallback-vscale",
        value_name = "N|auto",
        default_value = "auto"
    )]
    pub(crate) fallback_vscale: FallbackVscale,

    /// A dependency package interface: `NAME=PATH` loads the `.rri` at PATH
    /// under the package name NAME (which must match the interface's own
    /// header). Repeatable; names must be distinct, and neither `core` nor
    /// this compilation's package name. All transitive dependencies are
    /// necessary, in any order. See *agentic-note*: design-rri.
    #[arg(long = "extern", value_name = "NAME=PATH")]
    pub(crate) externs: Vec<crate::externs::ExternPair>,

    /// The source root a loaded interface's package-root-relative file table
    /// re-anchors onto: `NAME=DIR` applies to the `--extern` of the same
    /// NAME. Without it that interface's files load as unfetchable virtual
    /// files (locations degrade to name-only).
    #[arg(long = "extern-src", value_name = "NAME=DIR")]
    pub(crate) extern_srcs: Vec<crate::externs::ExternPair>,

    /// `rustc` used to compile polymorphic-FFI textures. A bare name resolves
    /// through `PATH` (the host-toolchain workflow: `--polyffi-rust-path
    /// rustc`); takes precedence over the `REUSSIR_RUSTC` environment
    /// variable and the built-in probe list.
    #[arg(long = "polyffi-rust-path", value_name = "PATH")]
    pub(crate) polyffi_rust_path: Option<PathBuf>,

    /// Directory searched for the Rust packages polymorphic-FFI textures
    /// link against (`rustc -L`) — `libreussir_rt` and friends. Repeatable;
    /// each directory becomes its own `-L`. Takes precedence over the
    /// `REUSSIR_RUSTC_DEPS` environment variable (itself a path-separated
    /// list) and the built-in probe list.
    #[arg(long = "polyffi-libdir", value_name = "DIR")]
    pub(crate) polyffi_libdir: Vec<PathBuf>,

    /// Destruction order: forward or backward (default). Resumed IR keeps its
    /// recorded order; an explicit conflicting order is rejected.
    #[arg(long = "drop-order")]
    pub(crate) drop_order: Option<DropOrder>,

    /// Let the token-reuse pass reuse tokens across function calls.
    #[arg(long = "reuse-across-call")]
    pub(crate) reuse_across_call: bool,

    /// Do not pass counted arguments borrowed. By default, at optimizing
    /// levels, a call whose caller keeps an argument goes to a clone of the
    /// callee that neither retains nor releases it, while last-use calls keep
    /// the owned callee and its in-place reuse.
    #[arg(long = "disable-borrow-analysis")]
    pub(crate) disable_borrow_analysis: bool,

    /// Instrument non-linear ffi/array usage: before every FFI-import call
    /// that consumes an rc'd ffi/array value, check its reference count and
    /// report the call's source location on stderr when it is not 1 — the
    /// signature that the foreign side copies-on-write instead of updating
    /// in place. Purely diagnostic; program semantics are unchanged.
    #[arg(long = "instrument-nonlinear-ffi")]
    pub(crate) instrument_nonlinear_ffi: bool,

    /// Write every token-reuse decision to this JSON file. The report uses a
    /// shared location table (including source ranges and nested call-site
    /// locations) and groups identical generic instances instead of repeating
    /// their source/sink locations. Requires an output past the `mlir` stage.
    #[arg(long = "token-reuse-remarks", value_name = "FILE")]
    pub(crate) token_reuse_remarks: Option<PathBuf>,

    /// Disable whole-program devirtualization of closures. WPD tags every
    /// closure vtable with its return-type family id, asserts it at the
    /// indirect eval/clone/drop call sites, and lets the backend's
    /// speculative WholeProgramDevirt fold single-implementation dispatches
    /// into guarded direct calls (direct call that inlines on the expected
    /// vtable, indirect fallback otherwise — sound on any world). Enabled by
    /// default at `-O aggressive` and `-O size`.
    #[arg(long = "no-closure-wpd")]
    pub(crate) no_closure_wpd: bool,

    /// Run a transform-dialect script at a named pipeline anchor:
    /// `<file.mlir>[@<anchor>]`, where `<anchor>` is `entry` (pure Reussir IR,
    /// before any pipeline pass) or `kernel` (loop nests as memref/scf/arith,
    /// before the LLVM descent; the default). Repeatable. The script must
    /// define `transform.named_sequence @__reussir_anchor_<anchor>` in a
    /// module with the `transform.with_named_sequence` attribute.
    #[arg(long = "transform-script")]
    pub(crate) transform_script: Vec<String>,

    /// Lay out compound record members in declaration order instead of the
    /// default packed order (members sorted by descending storage alignment,
    /// eliminating inter-member padding). Packing is the shipped default and
    /// the layout contract; this restores the unpacked layout.
    #[arg(long = "no-pack-record-members")]
    pub(crate) no_pack_record_members: bool,

    /// Run the MLIR backend single-threaded (disable its thread pool). Useful for
    /// deterministic diagnostics and for debugging under tools that dislike the
    /// backend's worker threads (e.g. some sanitizers/debuggers).
    #[arg(long = "disable-backend-multithreading")]
    pub(crate) disable_backend_multithreading: bool,

    /// Declare the sanitizers this build targets (repeatable). Every emitted
    /// function definition — including backend-outlined closure bodies and
    /// drop/acquire glue — is annotated with the matching LLVM function
    /// attribute (`sanitize_address`/`sanitize_memory`/`sanitize_thread`), so
    /// a downstream `clang -fsanitize=… -x ir` compile actually instruments
    /// the generated code: LLVM's sanitizer passes skip plain memory accesses
    /// in unannotated functions, while atomics and allocator interceptors
    /// stay visible either way — deceptively so. `leak` and `undefined` are
    /// accepted for uniformity but carry no function attribute (leak checking
    /// is a pure runtime mechanism; UBSan checks are emitted by the C/C++
    /// frontend, not an attribute-driven LLVM pass). The shadow-based kinds
    /// (`address`/`memory`/`thread`) require an explicit untagged
    /// `--nullary-variant-encoding` (`arch-independent` or `boxed`): a
    /// TBI-tagged immediate's top byte breaks shadow-address arithmetic.
    #[arg(long = "sanitizer", value_enum)]
    pub(crate) sanitizer: Vec<SanitizerCli>,

    /// Instrument the emitted LLVM IR with SanitizerCoverage (repeatable or
    /// comma-separated): normal variants (`func`, `bb`, `edge`,
    /// `trace-pc-guard`, `inline-8bit-counters`, `inline-bool-flag`,
    /// `trace-pc`, `pc-table`, `trace-cmp`, `trace-div`, `trace-gep`,
    /// `indirect-calls`, `stack-depth`, `no-prune`, `trace-loads`,
    /// `trace-stores`, `control-flow`, `opt-for-fuzzing`) or the `fuzzer`
    /// preset (pre-optimization `optforfuzzing` + `no-builtin-*` attributes
    /// and post-optimization `edge`, `inline-8bit-counters`, `pc-table`,
    /// `trace-cmp`, `indirect-calls`, `stack-depth`).
    #[arg(long = "sancov", value_name = "OPTION")]
    pub(crate) sancov: Vec<String>,

    /// Instrument only these demangled package, module, or function prefixes
    /// (repeatable), for SanitizerCoverage and for `--instrument-coverage`.
    /// Explicit includes replace the default test-package exclusion of fuzzing.
    /// `--sancov-include` is the same option. Without coverage, the scope
    /// options have no effect.
    #[arg(
        long = "coverage-include",
        alias = "sancov-include",
        value_name = "PATH"
    )]
    pub(crate) coverage_include: Vec<String>,

    /// Exclude these demangled prefixes from coverage (repeatable).
    /// `--sancov-exclude` is the same option.
    #[arg(
        long = "coverage-exclude",
        alias = "sancov-exclude",
        value_name = "PATH"
    )]
    pub(crate) coverage_exclude: Vec<String>,

    /// Instrument for libFuzzer (`--sancov fuzzer`), and when emitting an
    /// `executable`, link the `reussir-fuzzer` harness around the program's
    /// `reussir_fuzz_init` entry point instead of `#[main]`.
    #[arg(long = "fuzzer")]
    pub(crate) fuzzer: bool,

    /// Instrument the program for source-based code coverage, as clang
    /// `-fprofile-instr-generate -fcoverage-mapping` does. At exit, a linked
    /// program writes its counters to a `.profraw` file (`LLVM_PROFILE_FILE`
    /// sets the path) for `llvm-profdata merge` and `llvm-cov`. An `mlir` dump
    /// keeps its source locations, so a compile that resumes it can
    /// instrument it.
    #[arg(long = "instrument-coverage")]
    pub(crate) instrument_coverage: bool,

    /// Emit DWARF debug info (source locations, function/variable debug types).
    #[arg(short = 'g', long = "debug")]
    pub(crate) debug: bool,

    /// How nullary enum variants are represented. `arch-dependent` picks
    /// the best encoding the target supports: on aarch64 the TBI form (top
    /// byte = tag + 1, low bits = a per-tag dummy box; hardware top-byte
    /// ignore masks stray dereferences, and foreign code may decode the tag
    /// from the pointer without dereferencing); elsewhere it falls back to
    /// the arch-independent form. `arch-independent` uses no TBI/LAM-style
    /// pointer tricks on any target: the immediate is the dummy box address
    /// itself, with an immortal refcount — foreign code sees a
    /// layout-compatible box. `boxed` keeps the legacy heap-boxed layout.
    #[arg(long = "nullary-variant-encoding", value_enum,
          default_value_t = VariantEncoding::ArchDependent)]
    pub(crate) nullary_variant_encoding: VariantEncoding,

    /// Split codegen into this many units. Each function's body is emitted in
    /// exactly one unit (a stable hash of its mangled symbol picks which);
    /// with N > 1 the outputs are `<stem>.<i>.<ext>` siblings of `-o` and
    /// private functions get external visibility (cross-unit calls resolve at
    /// link time).
    #[arg(long = "codegen-units", default_value = "1")]
    pub(crate) codegen_units: u32,

    /// Compile up to this many units at once. The default uses available CPUs.
    /// The job limit from `rene` also applies.
    #[arg(long = "codegen-workers")]
    pub(crate) codegen_workers: Option<NonZeroUsize>,

    /// Omit source locations (the file table and `[start..end]` spans) from
    /// `hir`/`mir` outputs. The default output is lossless — it round-trips
    /// spans and file attribution — but structural readers (FileCheck tests,
    /// quick inspection) may prefer the bare program.
    #[arg(long = "no-source-locations")]
    pub(crate) no_source_locations: bool,

    /// Diagnostic colors: `auto` (when stderr is a terminal), `always`, or
    /// `never`.
    #[arg(long, value_enum, default_value_t = ColorChoice::Auto)]
    color: ColorChoice,

    /// Log the lowering/backend `tracing` events (to stderr) at DEBUG level.
    /// `RUST_LOG`, if set, takes precedence over this.
    #[arg(short = 'v', long = "verbose")]
    pub(crate) verbose: bool,
}

impl Cli {
    /// Each unit has its own MLIR context. Only a single module can use
    /// an internal MLIR pool, and only when the caller sets no worker limit.
    pub(crate) fn context(&self) -> reussir_backend::melior::Context {
        reussir_backend::context_with_threading(
            self.codegen_units == 1 && self.worker_limit().is_none(),
        )
    }

    pub(crate) fn worker_limit(&self) -> Option<NonZeroUsize> {
        if self.disable_backend_multithreading {
            return Some(NonZeroUsize::MIN);
        }
        let budget = std::env::var("REUSSIR_CODEGEN_WORKERS")
            .ok()
            .and_then(|s| s.parse().ok());
        self.codegen_workers.into_iter().chain(budget).min()
    }

    /// Resolve the CLI color policy against this process's stderr.
    pub(crate) fn use_color(&self) -> bool {
        use std::io::IsTerminal;

        self.color.enabled(std::io::stderr().is_terminal())
    }
}

/// The stage the input enters at: `--from` if given, else the extension. `-`
/// (stdin) has no extension, so it defaults to source.
pub(crate) fn resolve_input_stage(cli: &Cli, input: &Path) -> Result<Stage, String> {
    let stage = if let Some(from) = cli.from {
        from
    } else if input.as_os_str() == "-" {
        Stage::Rr
    } else {
        Stage::from_extension(input).ok_or_else(|| {
            format!(
                "cannot infer the input stage of `{}`; pass --from",
                input.display()
            )
        })?
    };
    if !stage.is_input() {
        return Err(format!(
            "`{stage}` is an output-only stage; it cannot be read as input"
        ));
    }
    Ok(stage)
}

/// The stage the driver stops at: `--emit` if given, else the output extension,
/// else an object file.
pub(crate) fn resolve_target(cli: &Cli) -> Result<Stage, String> {
    let stage = cli
        .emit
        .or_else(|| cli.output.as_deref().and_then(Stage::from_extension))
        .unwrap_or(Stage::Obj);
    if stage == Stage::Rr {
        return Err("`rr` is the source input, not an emittable stage".into());
    }
    Ok(stage)
}

pub(crate) fn resolve_drop_order(cli: &Cli, saved: Option<DropOrder>) -> Result<DropOrder, String> {
    if let (Some(requested), Some(saved)) = (cli.drop_order, saved)
        && requested != saved
    {
        return Err(format!(
            "--drop-order={requested} conflicts with serialized drop order `{saved}`"
        ));
    }
    Ok(saved.or(cli.drop_order).unwrap_or_default())
}

pub(crate) fn parse_opt(s: &str) -> Result<OptLevel, String> {
    match s {
        "none" => Ok(OptLevel::None),
        "default" => Ok(OptLevel::Default),
        "aggressive" => Ok(OptLevel::Aggressive),
        "size" => Ok(OptLevel::Size),
        other => Err(format!("unknown -O level `{other}`")),
    }
}

/// Parses the `--transform-script` specs: `<file>[@<anchor>]`, anchor
/// defaulting to `kernel`. The anchor is whatever follows the *last* `@`, so
/// a path may itself contain `@` as long as an explicit anchor is given.
pub(crate) fn parse_transform_scripts(specs: &[String]) -> Result<Vec<(Anchor, PathBuf)>, String> {
    specs
        .iter()
        .map(|spec| match spec.rsplit_once('@') {
            Some((path, anchor)) => match Anchor::parse(anchor) {
                Some(anchor) => Ok((anchor, PathBuf::from(path))),
                None => Err(format!(
                    "unknown anchor `{anchor}` in `--transform-script {spec}`: \
                     expected `entry` or `kernel` (append `@kernel` explicitly \
                     if the file name itself contains `@`)"
                )),
            },
            None => Ok((Anchor::Kernel, PathBuf::from(spec))),
        })
        .collect()
}

pub(crate) fn parse_reloc(s: &str) -> Result<RelocMode, String> {
    match s {
        "default" => Ok(RelocMode::Default),
        "pic" => Ok(RelocMode::Pic),
        "static" => Ok(RelocMode::Static),
        "dynamic-no-pic" => Ok(RelocMode::DynamicNoPic),
        other => Err(format!("unknown --relocation-mode `{other}`")),
    }
}

/// The input: a source cache with the file as [`FileId::ROOT`], and the bytes
/// of a binary IR file, which has no text for the cache.
pub(crate) struct Input {
    pub(crate) sources: SourceCache,
    binary: Option<Vec<u8>>,
}

impl Input {
    pub(crate) fn read(path: &Path, stage: Stage) -> Result<Input, String> {
        use std::io::Read;
        let is_stdin = path.as_os_str() == "-";
        let mut bytes = Vec::new();
        let read = if is_stdin {
            std::io::stdin().read_to_end(&mut bytes)
        } else {
            std::fs::File::open(path).and_then(|mut file| file.read_to_end(&mut bytes))
        };
        let name = if is_stdin {
            "<stdin>".to_owned()
        } else {
            path.display().to_string()
        };
        read.map_err(|e| format!("failed to read {name}: {e}"))?;
        let form = if is_compressed(&bytes) {
            Some("compressed")
        } else if is_binary(&bytes) {
            Some("binary IR")
        } else {
            None
        };
        if let Some(form) = form
            && !stage.is_serialized()
        {
            return Err(format!(
                "{name}: a {form} file cannot be read as `{stage}`; pass --from"
            ));
        }
        let failed = |e| format!("failed to read {name}: {e}");
        let bytes = Decompressor::default().content(bytes).map_err(failed)?;
        let mut sources = SourceCache::new();
        let binary = match Content::new(&bytes).map_err(failed)? {
            Content::Binary(_) => {
                sources.add_unavailable(name);
                Some(bytes)
            }
            Content::Text(text) if is_stdin => {
                sources.add_virtual(name, text);
                None
            }
            Content::Text(text) => {
                sources.add_file(path, text);
                None
            }
        };
        Ok(Input { sources, binary })
    }

    pub(crate) fn content(&self) -> Content<'_> {
        match &self.binary {
            Some(bytes) => Content::Binary(bytes),
            None => Content::Text(self.sources.source(FileId::ROOT)),
        }
    }
}

/// Writes a text or a serialized stage to `path`, or to stdout when it is `-`.
pub(crate) fn write_output(path: &Path, contents: &[u8]) -> Result<(), String> {
    if path.as_os_str() == "-" {
        use std::io::Write;
        std::io::stdout()
            .write_all(contents)
            .map_err(|e| format!("failed to write to stdout: {e}"))
    } else {
        std::fs::write(path, contents)
            .map_err(|e| format!("failed to write {}: {e}", path.display()))
    }
}

/// Install a `tracing` subscriber writing to **stderr** (so it never corrupts a
/// `-o -` stdout dump). `RUST_LOG` wins if set; otherwise `-v` selects DEBUG and
/// the default is quiet (WARN).
pub(crate) fn init_tracing(verbose: bool, color: bool) {
    use tracing_subscriber::EnvFilter;
    let filter = EnvFilter::try_from_default_env()
        .unwrap_or_else(|_| EnvFilter::new(if verbose { "debug" } else { "warn" }));
    let _ = tracing_subscriber::fmt()
        .with_env_filter(filter)
        .with_ansi(color)
        .with_writer(std::io::stderr)
        .try_init();
}
