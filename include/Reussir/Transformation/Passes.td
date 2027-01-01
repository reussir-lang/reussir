//===----------------------------------------------------------------------===//
//
// Part of the Reussir Project, dual licensed under the Apache License v2.0 or
// the MIT License.
// See https://github.com/reussir-lang/reussir/blob/main/LICENSE for license
// information.
// SPDX-License-Identifier: Apache-2.0 OR MIT
//
//===----------------------------------------------------------------------===//
///
/// \file
/// This file defines the transformation and analysis passes for the Reussir
/// dialect.
///
//===----------------------------------------------------------------------===//

#ifndef REUSSIR_TRANSFORMATION_PASSES_TD
#define REUSSIR_TRANSFORMATION_PASSES_TD

include "mlir/Pass/PassBase.td"

//===----------------------------------------------------------------------===//
// SpecialPointerTag
//===----------------------------------------------------------------------===//
def ReussirSpecialPointerTagPass
    : Pass<"reussir-special-pointer-tag", "::mlir::ModuleOp"> {
  let summary = "encode nullary variants as tagged pointer immediates";
  let description = [{
    `reussir-special-pointer-tag` rewrites nullary variant constructions of
    shared rc-boxed enums into `reussir.rc.tagged` immediates pointing at
    per-tag dummy boxes (no allocation) and stamps the module with the
    chosen encoding so the LLVM lowering steers refcount stores away from
    the dummy boxes on taggable types. Two encodings exist: `tbi` (top byte
    = tag + 1; hard-depends on hardware top-byte-ignore, aarch64) and
    `immortal` (plain dummy address with an immortal refcount; no
    architectural dependency).
  }];
  let options = [Option<"encoding", "encoding", "std::string",
                        /*default=*/"\"tbi\"",
                        "Immediate encoding: 'tbi' or 'immortal'">];
  let dependentDialects = ["::reussir::ReussirDialect"];
}

//===----------------------------------------------------------------------===//
// ClosureBetaReduction
//===----------------------------------------------------------------------===//
def ReussirClosureBetaReductionPass
    : Pass<"reussir-closure-beta-reduction", "::mlir::ModuleOp"> {
  let summary = "beta-reduce closure apply/eval chains";
  let description = [{
    `reussir-closure-beta-reduction` walks each `closure.eval`'s operand up
    the def-use chain, folding single-use `closure.uniqify`/`closure.apply`
    links into the eval's fused `with` pack. A chain bottoming at a
    single-use inlined `closure.create` is a visible beta redex: the body is
    spliced in place of the eval with the pack substituted for its
    parameters, and every intermediate operation (chain, create, dead token)
    is erased. Any other root leaves the fused eval, which the SCF-ops
    lowering expands as ONE uniqueness resolution + unchecked applies +
    plain eval — the intermediate uniqueness checks of the folded chain
    collapse into one. The same reduction applies when the closure is carried
    through a nest containing only LoopLike operations and `cell.rmw`, and
    when it is consumed in the arms of a branching operation: the chain moves
    into the arm that evaluates it, and a release of an unevaluated chain
    becomes the release of its captures.

    A closure literal passed to a function that only retains, releases,
    evaluates, or forwards it to its own recursive calls is specialized away:
    the call goes to a private copy of the callee that takes the literal's
    captures instead of the closure, with the literal's body spliced at each
    evaluation.

    Runs after the inliner (so cross-function create→eval pairs are visible)
    and before token instantiation / closure outlining (bodies are still
    inline regions). Intended for aggressive optimization only: inlining
    closure bodies detaches the code from the closure abstraction the
    programmer wrote, which hurts debuggability.
  }];
  let dependentDialects = ["::reussir::ReussirDialect"];
  let options =
      [Option<"maxCalleeOps", "max-callee-ops", "unsigned", "512",
              "Only specialize callees with at most this many operations.">,
       Option<"maxCopiesPerCallee", "max-copies-per-callee", "unsigned", "8",
              "Specialize each callee for at most this many literals.">];
}

//===----------------------------------------------------------------------===//
// RcCreateSink
//===----------------------------------------------------------------------===//
def ReussirRcCreateSinkPass
    : Pass<"reussir-rc-create-sink", "::mlir::func::FuncOp"> {
  let summary = "sink rc.create operations";
  let description = [{
    `reussir-rc-create-sink` sinks `reussir.rc.create` operations into ensure
    scf for better copy avoidance.
  }];
  let dependentDialects = ["::reussir::ReussirDialect"];
}

//===----------------------------------------------------------------------===//
// RcCreateFusion
//===----------------------------------------------------------------------===//
def ReussirRcCreateFusionPass
    : Pass<"reussir-rc-create-fusion", "::mlir::func::FuncOp"> {
  let summary = "fuse record materialization into rc.create operations";
  let description = [{
    `reussir-rc-create-fusion` fuses `reussir.record.variant` and
    `reussir.record.compound` producers into dedicated RC creation operations.
    For `variant(compound(...))`, it performs a total fusion into
    `reussir.rc.create_variant`.
  }];
  let dependentDialects = ["::reussir::ReussirDialect"];
}

//===----------------------------------------------------------------------===//
// PartialMove
//===----------------------------------------------------------------------===//
def ReussirEarlyPartialMovePass
    : Pass<"reussir-early-partial-move", "::mlir::func::FuncOp"> {
  let summary = "schedule fresh owned constructions before inlining";
  let description = [{
    `reussir-early-partial-move` recognizes a closed fresh-owned construction
    placed immediately after a call despite all inputs being available before
    it. If the chain consumes a retained projected owner, it moves the
    compound, variant, and allocation before the call. This changes placement
    rather than RC volume and recovers the ordering available to
    hand-scheduled source.

    This pass deliberately omits complete-owner scheduling and adjacent
    retain/decrement fusion. Those rewrites remain in
    `reussir-partial-move`, after dispatch fusion has exposed their canonical
    late forms.
  }];
  let dependentDialects = ["::reussir::ReussirDialect"];
}

def ReussirPartialMovePass
    : Pass<"reussir-partial-move", "::mlir::func::FuncOp"> {
  let summary = "recognize and materialize partial moves";
  let description = [{
    `reussir-partial-move` recognizes a projection-only compound owner whose
    last projection appears after an earlier extracted member is consumed.
    When all nontrivial top-level members transfer, it gathers the canonical
    extraction chains at the first consuming use and advances the root
    decrement to that ownership cut. It rejects control flow and any crossed
    count observation that may alias the root. Complete transfer is required
    because an unbound member's early drop may invoke observable cleanup glue.

    For shared boxed owners, the already-adjacent retain/decrement pattern is
    the degenerate case. Both forms materialize as a tagless destructuring
    decrement whose `boundMembers` transfer on the unique path and
    rematerialize their retains on the shared path.
  }];
  let dependentDialects = ["::reussir::ReussirDialect"];
}

//===----------------------------------------------------------------------===//
// RcDispatchFusion
//===----------------------------------------------------------------------===//
def ReussirRcDispatchFusionPass
    : Pass<"reussir-rc-dispatch-fusion", "::mlir::func::FuncOp"> {
  let summary = "fuse pattern-match consumption into destructuring decrements";
  let description = [{
    `reussir-rc-dispatch-fusion` recognizes a borrowing `record.dispatch`
    whose arm retains its bound members and then decrements the scrutinee,
    erases the bound retains, and tags the decrement with the arm's tag and
    bound member indices (Koka's `dropn_reuse` shape). The decrement
    expansion then releases the box *shallowly*: on the unique path bound
    members transfer with the arm and only unbound rc members are released;
    on the shared path the bound members are retained. A preceding increment
    cancels against the destructuring decrement in
    `reussir-inc-dec-cancellation` by rematerializing the bound retains.

  }];
  let dependentDialects = ["::reussir::ReussirDialect"];
}

//===----------------------------------------------------------------------===//
// InferVariantTag
//===----------------------------------------------------------------------===//
def ReussirInferVariantTagPass
    : Pass<"reussir-infer-variant-tag", "::mlir::func::FuncOp"> {
  let summary = "infer variant tags for drop operations";
  let description = [{
    `reussir-infer-variant-tag` infers variant tags for drop operations.
  }];

  let dependentDialects = ["::reussir::ReussirDialect"];
}

//===----------------------------------------------------------------------===//
// IncDecCancellation
//===----------------------------------------------------------------------===//
def ReussirIncDecCancellationPass
    : Pass<"reussir-inc-dec-cancellation", "::mlir::func::FuncOp"> {
  let summary = "cancel out adjacent increment and decrement operations";
  let description = [{
    `reussir-inc-dec-cancellation` cancels out adjacent increment and decrement
    operations.
  }];

  let dependentDialects = ["::reussir::ReussirDialect"];
}

//===----------------------------------------------------------------------===//
// TokenReuse
//===----------------------------------------------------------------------===//
def ReussirTokenReusePass
    : Pass<"reussir-token-reuse", "::mlir::func::FuncOp"> {
  let summary = "reuse tokens for operations";
  let description = [{
    `reussir-token-reuse` reuses tokens for operations.
  }];

  let options = [Option<"reuseAcrossCall", "reuse-across-call", "bool",
                        /*default=*/"false",
                        "allow token reuse across function calls (may increase "
                        "peak heap usage)">,
                 Option<"emitRemarks", "emit-remarks", "bool",
                        /*default=*/"false",
                        "emit structured remarks for every allocation/reuse "
                        "decision">,
  ];

  let dependentDialects = ["::reussir::ReussirDialect"];
}

//===----------------------------------------------------------------------===//
// InvariantGroupAnalysis
//===----------------------------------------------------------------------===//
def ReussirInvariantGroupAnalysisPass
    : Pass<"reussir-invariant-group-analysis", "::mlir::func::FuncOp"> {
  let summary = "mark ref.load operations with invariant_group attribute";
  let description = [{
    `reussir-invariant-group-analysis` uses sparse forward dataflow analysis
    to determine which `ref.load` operations can be marked with invariant_group.
    A load is marked when its ref operand provably originates from `rc.borrow`
    or `closure.inspect_payload` through a chain of `ref.project` operations,
    and no projection in the chain goes through a flex reference's mutable field.
  }];
  let dependentDialects = ["::reussir::ReussirDialect"];
}

def ReussirUniqueCarryingRecursionAnalysisPass
    : Pass<"reussir-unique-carrying-recursion-analysis", "::mlir::ModuleOp"> {
  let summary =
      "analyze uniqueness-carrying recursion and outline unique clones";
  let description = [{
    `reussir-unique-carrying-recursion-analysis` computes, per rc-typed
    function result, whether the returned value is on every path either
    fresh (an `rc.create*` with an initialized count, never shared
    afterwards) or one of the function's own rc arguments passed through
    unshared — a Kleene iteration over demand-driven provenance summaries.
    Functions and structured-control-flow ops whose rc results all qualify
    are marked `reussir.carrying_uniqueness`. When a carrying function is
    directly self-recursive and a self call's carried arguments are provably
    unique, the pass creates internal `.unique` clones (marked
    `reussir.unique_clone`) that assert argument uniqueness at entry and
    rewrites the provable self calls to use them, one clone per provable
    assumption set. Provenance is traced only through region ops whose
    results are exhaustively yield-defined (`scf.if`, `scf.index_switch`,
    `scf.execute_region`, `reussir.record.dispatch`,
    `reussir.array.with_unique_view`); values with retaining or multiple
    consuming users are disqualified — see the pass source header for the
    soundness argument.
  }];
  let dependentDialects = ["::reussir::ReussirDialect",
                           "::mlir::func::FuncDialect",
                           "::mlir::scf::SCFDialect",
                           "::mlir::LLVM::LLVMDialect"];
}

def ReussirTRMCRecursionAnalysisPass
    : Pass<"reussir-trmc-recursion-analysis", "::mlir::ModuleOp"> {
  let summary =
      "tail recursion modulo constructors via first-class constructor contexts";
  let description = [{
    `reussir-trmc-recursion-analysis` splits every directly self-recursive
    function returning an rc-boxed value whose recursion feeds a fused
    `reussir.rc.create_compound`/`reussir.rc.create_variant` field into a thin
    wrapper and an internal `.trmc` helper threading a `!reussir.cctx`
    accumulator. Constructor leaves allocate with holes, `cctx.extend` the
    context, and tail-call the helper (a loop after lowering); plain self tail
    calls thread the context through; every other leaf completes the context
    with `cctx.apply`. Multiple recursive fields in one create recurse through
    fresh single-node contexts, with the last field carrying the loop.
    A self call is linearized only when each operation between it and its
    leaf is speculatable and has no effect that conflicts with the callee's:
    pure operations, reads of immutable memory, and the bookkeeping of retains
    and releases. Otherwise the call stays in place, as it does across a manual
    count change (an `unsafe` retain or release), across a release whose
    cleanup is observable (a foreign hook, the drop of a closure), and across
    a release when the call borrows a value that only this function keeps
    alive.
    Because every return leaf has a sound rewrite, mixed functions — where
    some arms pass the recursive result through another call first — keep
    full coverage of their constructor arms.
  }];
  let dependentDialects = ["::reussir::ReussirDialect",
                           "::mlir::func::FuncDialect",
                           "::mlir::scf::SCFDialect", "::mlir::ub::UBDialect",
                           "::mlir::LLVM::LLVMDialect"];
}

def ReussirDefaultInlinerPass
    : Pass<"reussir-default-inliner", "::mlir::ModuleOp"> {
  let summary = "the pipeline's inliner: one iteration, canonicalize between";
  let description = [{
    `reussir-default-inliner` runs MLIR's SCC inliner with the pipeline's
    fixed policy, configured programmatically (no textual pass options, no
    pass-registry resolution): a single inlining iteration, and a callable
    optimizer that canonicalizes with region simplification disabled.

    One iteration avoids repeatedly expanding recursive SCCs across rounds.
    It retains bottom-up processing across SCCs, subject to MLIR's legality
    checks and the profitability rules below. Region simplification stays
    off in the callable optimizer to match the rest of the pipeline.

    The other load-bearing part is the callee size cap. The inliner works
    bottom-up, so by the time a caller is processed its callees already
    contain everything inlined into *them*; with no cap, each level of the
    call tree copies its callees' fully-inlined bodies into every call
    site, and module size grows geometrically in call-tree depth — the
    acquire/drop expansions that run later then multiply whatever was
    duplicated. The cap lets small helpers inline everywhere (where the
    rc-pairing passes profit from seeing through the call) while the big
    already-inlined bodies stay shared. The pass does not inline a callee with
    `llvm.cold`.

    Within that one iteration, MLIR also visits calls introduced by earlier
    inlining. Its inline history stops a chain when a callee repeats, but
    chains through distinct members of a recursive SCC can still duplicate
    substantial code. Record each call's original enclosing function and
    decline calls that have moved into another function when their callee
    belongs to an initially recursive SCC. Original calls and calls into
    non-recursive callees still use the existing legality and size checks.
    Temporary origin attributes are removed after inlining.

    This is a growth heuristic, not a global code-size bound or an exact
    recursion-unrolling depth. Callables can already contain inlined code;
    unresolved recursion and calls newly created without origin attributes
    are not covered by this guard.
  }];
  let options =
      [Option<"maxCalleeOps", "max-callee-ops", "unsigned", "256",
              "Only inline callees with at most this many operations "
              "(counted recursively through nested regions).">];
}

def ReussirSCCPPass : Pass<"reussir-sccp", "::mlir::ModuleOp"> {
  let summary = "MLIR's SCCP, interprocedural while the call sites allow";
  let description = [{
    `reussir-sccp` runs MLIR's `sccp` on the whole module, across calls,
    when the module's call sites are within a budget, and on each function
    alone otherwise.

    Interprocedural dataflow can repeatedly scan a callable's known call
    sites when its argument or return information changes. The budget is
    a heuristic for that fan-in cost: the sum, over callees with bodies,
    of the square of their call-site counts. External declarations do not
    count. The default threshold is 2^22; it is not a runtime bound.

    Above the budget, stock SCCP runs on each `func.func` in the pipeline's
    flat module. This preserves local constant propagation but gives up
    propagation of arguments and results across calls at this stage.
    Neither mode promises linear running time, and later LLVM optimization
    need not recover every lost interprocedural opportunity.
  }];
  let options =
      [Option<"maxCallSitePairs", "max-call-site-pairs", "uint64_t",
              "uint64_t(1) << 22",
              "Run SCCP across calls only while the sum over callees of the "
              "square of their number of call sites is at most this.">];
}

def ReussirPjrtDonationPass : Pass<"reussir-pjrt-donation", "::mlir::ModuleOp"> {
  let summary = "Prove PJRT donation permission and retain runtime guards";
  let options = [
    Option<"inferDonation", "infer-donation", "bool", "true",
      "Infer optional donation permission; explicit contracts are retained">,
    Option<"maxAnalysisWork", "max-analysis-work", "uint64_t", "1000000", "Maximum analysis work items">
  ];
  let statistics = [
    Statistic<"analysisWork", "analysis-work", "Analysis work items">,
    Statistic<"exhaustedAnalyses", "analysis-budget-exhausted", "Conservative analysis budget fallbacks">,
    Statistic<"staticDonors", "static-donors", "Statically exclusive input sites">,
    Statistic<"guardedDonors", "guarded-donors", "Dynamically guarded input sites">
  ];
  let dependentDialects = ["::reussir::ReussirDialect", "::mlir::arith::ArithDialect", "::mlir::func::FuncDialect"];
}

//===----------------------------------------------------------------------===//
// BorrowAnalysisRemark
//===----------------------------------------------------------------------===//
def ReussirBorrowAnalysisRemarkPass
    : Pass<"reussir-borrow-analysis-remark", "::mlir::ModuleOp"> {
  let summary = "report borrowable parameters and live-through call sites";
  let description = [{
    `reussir-borrow-analysis-remark` changes nothing. It emits an analysis
    remark (category `Borrow`, subcategory `Analysis`) for every counted
    parameter that could be borrowed (`BorrowableParameter`), and for every
    argument a direct call passes at such a position: `LiveThrough` when the
    caller keeps its own reference across the call, so the call could pass
    it borrowed without changing any reuse decision or lifetime, and
    `LastUse` otherwise (it stays owned). Select them with
    `--remarks-filter=Borrow`. See `Reussir/Analysis/BorrowAnalysis.h` for
    the rules.
  }];
  let dependentDialects = ["::reussir::ReussirDialect",
                           "::mlir::func::FuncDialect"];
}

//===----------------------------------------------------------------------===//
// BorrowSpecialization
//===----------------------------------------------------------------------===//
def ReussirBorrowSpecializationPass
    : Pass<"reussir-borrow-specialization", "::mlir::ModuleOp"> {
  let summary = "pass counted arguments borrowed where the caller keeps them";
  let description = [{
    `reussir-borrow-specialization` switches every call that passes a
    live-through argument at a borrowable position (`BorrowAnalysis`) to a
    private clone of the callee that takes it borrowed (`#reussir.borrowed`).
    The caller's retain feeding the call goes away; the
    owned original preserves reuse. Allocation-free self-recursive traversals
    also borrow at last-use entry calls when the root is shared; a wrapper
    checks uniqueness and releases the root after the borrowed call. Unique
    roots keep the owned path, freeing nodes as they are visited. In a clone, the borrowed parameters and the counted values loaded
    through them are alive for the whole call: those that the body only
    releases or passes at borrowable positions lose their retains and
    releases, and those calls go to borrowed clones as well. The pass runs
    on frontend IR, before
    inlining, uniqueness analysis and token instantiation.
  }];
  let dependentDialects = ["::reussir::ReussirDialect",
                           "::mlir::func::FuncDialect",
                           "::mlir::arith::ArithDialect",
                           "::mlir::scf::SCFDialect",
                           "::mlir::LLVM::LLVMDialect"];
}

//===----------------------------------------------------------------------===//
// InstrumentCoverage
//===----------------------------------------------------------------------===//
def ReussirInstrumentCoveragePass
    : Pass<"reussir-instrument-coverage", "::mlir::ModuleOp"> {
  let summary = "add source-based coverage counters to functions";
  let description = [{
    `reussir-instrument-coverage` adds `llvm.instrprof.increment` counters to
    each `func.func` that has a body, a `FileLineColRange` location, and
    coverage enabled (`coverageEnabled`). Counter 0 counts the function
    entry. Each region of an op that implements `RegionBranchOpInterface`
    gets a counter at the start of its entry block when an op in the region
    has a location. The pass writes the counters, the function hash and the
    source span of each counter into the `reussir.coverage.map` attribute of
    the function. Run it on frontend IR, before inlining.
  }];
  let dependentDialects = [
    "::mlir::LLVM::LLVMDialect",
    "::reussir::ReussirDialect"
  ];
}

//===----------------------------------------------------------------------===//
// EmitCoverageMapping
//===----------------------------------------------------------------------===//
def ReussirEmitCoverageMappingPass
    : Pass<"reussir-emit-coverage-mapping", "::mlir::ModuleOp"> {
  let summary = "write the source coverage mapping as LLVM globals";
  let description = [{
    `reussir-emit-coverage-mapping` reads and removes the
    `reussir.coverage.map` attribute of each function. It writes the globals
    that clang writes for `-fcoverage-mapping`: a `__covrec_<name hash>u`
    record for each function, and the `__llvm_coverage_mapping` header with
    the file names. `llvm::coverage::CoverageMappingWriter` encodes the code
    regions and the branch regions. The section names come from the
    `llvm.target_triple` of the module. `llvm.used` keeps the globals. Run
    the pass immediately after `reussir-instrument-coverage`.
  }];
  let options = [Option<"compilationDir", "compilation-dir", "std::string",
                        /*default=*/"",
                        "The directory of relative file names (the default "
                        "is the current directory)">];
  let dependentDialects = [
    "::mlir::LLVM::LLVMDialect",
    "::reussir::ReussirDialect"
  ];
}

//===----------------------------------------------------------------------===//
// EmitCoverageUnusedNames
//===----------------------------------------------------------------------===//
def ReussirEmitCoverageUnusedNamesPass
    : Pass<"reussir-emit-coverage-unused-names", "::mlir::ModuleOp"> {
  let summary = "list the PGO names that no counter increment uses";
  let description = [{
    A pass such as `symbol-dce` can remove an instrumented function. Its
    coverage record stays, but no increment uses its `__profn_` global, so
    `InstrProfilingLoweringPass` does not write the name. Then `llvm-cov`
    cannot read the coverage of the binary. This pass lists each `__profn_`
    global with no use in `__llvm_coverage_names`, as clang does for the
    functions that it does not emit. The lowering then writes these names.
    Run the pass after the last pass that can remove functions.
  }];
  let dependentDialects = ["::mlir::LLVM::LLVMDialect"];
}

#endif // REUSSIR_TRANSFORMATION_PASSES_TD
