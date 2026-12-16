// Part of the Reussir Project, dual licensed under Apache-2.0 OR MIT.
#ifdef REUSSIR_ENABLE_OPENXLA
#include "Reussir/Analysis/PjrtDonationAnalysis.h"
#include "Reussir/Conversion/Passes.h"
#include "Reussir/IR/ReussirOps.h"
#include "Reussir/Transformation/Passes.h"
#include <gtest/gtest.h>
#include <mlir/IR/Matchers.h>
#include <mlir/IR/Verifier.h>
#include <mlir/Parser/Parser.h>
#include <mlir/Pass/PassManager.h>
#include <mlir/Transforms/Passes.h>
import reussir.test;
void registerIfrtDialectsAndPasses(mlir::DialectRegistry &registry);
namespace reussir {
namespace {
std::string program(unsigned calls) {
  std::string source = R"mlir(
#s = #ifrt.sharding_param<1 to [0] on 1>
!I = !ifrt.array<tensor<4xf32>, #s, [0]>
!R = !reussir.rc<!reussir.array<4 x f32, #reussir.target<devices = [0], sharding = #s>>>
module {
)mlir";
  for (unsigned i = 0; i < calls; ++i) {
    source += "func.func @host" + std::to_string(i) +
              R"mlir((%a: !R) -> !R attributes {ifrt.function} {
  %v = reussir.array.to_ifrt %a : !R -> !I
  %o, %c = ifrt.Call @kernel::@main(%v) on devices [0] : (!I) -> !I
  %r = reussir.array.from_ifrt %o : !I -> !R
  reussir.rc.dec(%a : !R)
  return %r : !R
}
)mlir";
  }
  source += R"mlir(
module @kernel attributes {sym_visibility = "private"} {
  func.func @main(%x: tensor<4xf32>) -> tensor<4xf32> {
    %one = stablehlo.constant dense<1.0> : tensor<4xf32>
    %r = stablehlo.add %x, %one : tensor<4xf32>
    return %r : tensor<4xf32>
  }
}
})mlir";
  return source;
}
void load(mlir::MLIRContext &context) {
  mlir::DialectRegistry registry;
  registerIfrtDialectsAndPasses(registry);
  context.appendDialectRegistry(registry);
  context.loadAllAvailableDialects();
}
mlir::LogicalResult prepare(mlir::ModuleOp module) {
  mlir::PassManager pm(module.getContext());
  pm.addPass(createReussirIFRTJustInTimeTransformPass());
  pm.addPass(mlir::createSymbolDCEPass());
  return pm.run(module);
}
mlir::LogicalResult donate(mlir::ModuleOp module,
                           ReussirPjrtDonationPassOptions options = {}) {
  mlir::PassManager pm(module.getContext());
  pm.addPass(createReussirPjrtDonationPass(options));
  return pm.run(module);
}
} // namespace

TEST_F(ReussirTest, PjrtDonationSharedKernelAndIdempotence) {
  load(*context);
  auto module = parse(program(100));
  ASSERT_TRUE(module);
  ASSERT_TRUE(mlir::succeeded(prepare(*module)));
  ASSERT_TRUE(mlir::succeeded(donate(*module)));
  EXPECT_EQ(llvm::range_size(module->getOps<ReussirIFRTBytecodeOp>()), 1u);
  unsigned calls = 0;
  module->walk([&](ReussirPJRTJitCallOp call) {
    ++calls;
    EXPECT_EQ(call.getDonationGuards().size(), 1u);
    EXPECT_EQ(call.getDonationMapping().size(), 1u);
  });
  EXPECT_EQ(calls, 100u);
  ASSERT_TRUE(mlir::succeeded(donate(*module)));
  EXPECT_EQ(llvm::range_size(module->getOps<ReussirIFRTBytecodeOp>()), 1u);
}

TEST_F(ReussirTest, PjrtDonationLeavesBytecodeUnchanged) {
  load(*context);
  auto module = parse(program(1));
  ASSERT_TRUE(module);
  ASSERT_TRUE(mlir::succeeded(prepare(*module)));
  ASSERT_TRUE(mlir::succeeded(donate(*module)));
  unsigned donors = 0, baseline = 0;
  for (auto code : module->getOps<ReussirIFRTBytecodeOp>()) {
    EXPECT_TRUE(mlir::succeeded(code.verify()));
    auto kernel = mlir::parseSourceString<mlir::ModuleOp>(code.getBytecode(),
                                                          context.get());
    ASSERT_TRUE(kernel);
    auto entry = kernel->lookupSymbol<mlir::func::FuncOp>("main");
    if (entry.getArgAttr(0, "jax.buffer_donor"))
      ++donors;
    else
      ++baseline;
  }
  EXPECT_EQ(donors, 0u);
  EXPECT_EQ(baseline, 1u);
}

TEST_F(ReussirTest, PjrtDonationInferenceCanBeDisabled) {
  load(*context);
  auto module = parse(program(2));
  ASSERT_TRUE(module);
  ASSERT_TRUE(mlir::succeeded(prepare(*module)));
  ReussirPjrtDonationPassOptions options;
  options.inferDonation = false;
  for (unsigned run = 0; run < 2; ++run) {
    ASSERT_TRUE(mlir::succeeded(donate(*module, options)));
    EXPECT_EQ(llvm::range_size(module->getOps<ReussirIFRTBytecodeOp>()), 1u);
    unsigned calls = 0;
    module->walk([&](ReussirPJRTJitCallOp call) {
      ++calls;
      ASSERT_EQ(call.getDonationGuards().size(), 1u);
      EXPECT_TRUE(
          mlir::matchPattern(call.getDonationGuards()[0], mlir::m_Zero()));
      EXPECT_FALSE(call.getInputs()[0]
                       .getDefiningOp<ReussirArrayToIfrtOp>()
                       .getMayDonate());
    });
    EXPECT_EQ(calls, 2u);
    auto code = *module->getOps<ReussirIFRTBytecodeOp>().begin();
    auto kernel = mlir::parseSourceString<mlir::ModuleOp>(code.getBytecode(),
                                                          context.get());
    ASSERT_TRUE(kernel);
    auto entry = kernel->lookupSymbol<mlir::func::FuncOp>("main");
    EXPECT_FALSE(entry.getArgAttr(0, "jax.buffer_donor"));
    EXPECT_FALSE(entry.getArgAttr(0, "tf.aliasing_output"));
  }
}

TEST_F(ReussirTest, PjrtDonationBudgetsFallBackWithoutGuards) {
  load(*context);
  for (unsigned kind = 0; kind < 1; ++kind) {
    auto module = parse(program(2));
    ASSERT_TRUE(module);
    ASSERT_TRUE(mlir::succeeded(prepare(*module)));
    ReussirPjrtDonationPassOptions options;
    options.maxAnalysisWork = 1;
    ASSERT_TRUE(mlir::succeeded(donate(*module, options)));
    EXPECT_EQ(llvm::range_size(module->getOps<ReussirIFRTBytecodeOp>()), 1u);
    module->walk([](ReussirPJRTJitCallOp call) {
      ASSERT_EQ(call.getDonationGuards().size(), 1u);
      EXPECT_TRUE(
          mlir::matchPattern(call.getDonationGuards()[0], mlir::m_Zero()));
    });
  }
}

TEST_F(ReussirTest, PjrtDonationAnalysisWorkIsBounded) {
  load(*context);
  auto module = parse(program(1000));
  ASSERT_TRUE(module);
  ASSERT_TRUE(mlir::succeeded(prepare(*module)));
  PjrtDonationAnalysis analysis(*module, 64);
  module->walk([&](ReussirPJRTJitCallOp call) {
    auto view = call.getInputs()[0].getDefiningOp<ReussirArrayToIfrtOp>();
    EXPECT_EQ(analysis.analyze(view.getArray(), call),
              PjrtDonationAnalysis::Decision::Forbidden);
  });
  EXPECT_TRUE(analysis.exhausted());
  EXPECT_LE(analysis.getWork(), 64u);
}

TEST_F(ReussirTest, PjrtDonationSolverBudgetDiscardsPartialFacts) {
  load(*context);
  auto source = program(1);
  auto view = source.find("%v = reussir.array.to_ifrt %a");
  ASSERT_NE(view, std::string::npos);
  source.replace(view, std::string("%v = reussir.array.to_ifrt %a").size(),
                 R"mlir(%condition = reussir.rc.is_unique(%a : !R) : i1
  %forwarded = scf.if %condition -> !R {
    scf.yield %a : !R
  } else {
    scf.yield %a : !R
  }
  %v = reussir.array.to_ifrt %forwarded)mlir");
  source.replace(source.find("reussir.rc.dec(%a"),
                 std::string("reussir.rc.dec(%a").size(),
                 "reussir.rc.dec(%forwarded");
  auto module = parse(source);
  ASSERT_TRUE(module);
  ASSERT_TRUE(mlir::succeeded(prepare(*module)));
  PjrtDonationAnalysis complete(*module);
  ASSERT_FALSE(complete.exhausted());
  PjrtDonationAnalysis partial(*module, complete.getWork() + 1);
  ASSERT_FALSE(partial.exhausted());
  module->walk([&](ReussirPJRTJitCallOp call) {
    auto view = call.getInputs()[0].getDefiningOp<ReussirArrayToIfrtOp>();
    EXPECT_EQ(complete.analyze(view.getArray(), call),
              PjrtDonationAnalysis::Decision::Guarded);
    EXPECT_EQ(partial.analyze(view.getArray(), call),
              PjrtDonationAnalysis::Decision::Forbidden);
  });
  EXPECT_TRUE(partial.exhausted());
}

TEST_F(ReussirTest, PjrtDonationRejectsInvalidContract) {
  load(*context);
  auto module = parse(program(1));
  ASSERT_TRUE(module);
  ASSERT_TRUE(mlir::succeeded(prepare(*module)));
  ASSERT_TRUE(mlir::succeeded(donate(*module)));
  module->walk([&](ReussirPJRTJitCallOp call) {
    mlir::OpBuilder builder(context.get());
    call.setDonationMappingAttr(builder.getDenseI32ArrayAttr({1}));
    mlir::ScopedDiagnosticHandler suppress(
        context.get(), [](mlir::Diagnostic &) { return mlir::success(); });
    EXPECT_TRUE(mlir::failed(call.verify()));
  });
}
TEST_F(ReussirTest, PjrtDonationExplicitContractIsRetainedForRuntime) {
  load(*context);
  for (bool infer : {false, true}) {
    SCOPED_TRACE(infer ? "inference enabled" : "inference disabled");
    ReussirPjrtDonationPassOptions options;
    options.inferDonation = infer;
    for (bool alias : {false, true}) {
      auto module = parse(program(1));
      ASSERT_TRUE(module);
      ASSERT_TRUE(mlir::succeeded(prepare(*module)));
      module->walk([&](ReussirPJRTJitCallOp call) {
        mlir::OpBuilder builder(context.get());
        call.getInputs()[0].getDefiningOp<ReussirArrayToIfrtOp>().setMayDonate(
            true);
        if (alias)
          call.setIoAliasesAttr(
              builder.getArrayAttr({builder.getDenseI32ArrayAttr({0, 0})}));
        else
          call.setDonatedInputIndicesAttr(builder.getDenseI32ArrayAttr({0}));
      });
      ASSERT_TRUE(mlir::succeeded(donate(*module, options)));
      module->walk([&](ReussirPJRTJitCallOp call) {
        auto code =
            module->lookupSymbol<ReussirIFRTBytecodeOp>(call.getCalleeAttr());
        ASSERT_TRUE(code);
        auto kernel = mlir::parseSourceString<mlir::ModuleOp>(
            code.getBytecode(), context.get());
        ASSERT_TRUE(kernel);
        auto entry = kernel->lookupSymbol<mlir::func::FuncOp>("main");
        EXPECT_FALSE(entry.getArgAttr(0, "tf.aliasing_output"));
        EXPECT_FALSE(entry.getArgAttr(0, "jax.buffer_donor"));
        EXPECT_EQ(call.getDonationGuards().size(), 1u);
        EXPECT_TRUE(call->hasAttr("pjrt.donation_planned"));
        EXPECT_EQ(alias ? call.getIoAliases().size()
                        : call.getDonatedInputIndices().size(),
                  1u);
      });
      ASSERT_TRUE(mlir::succeeded(donate(*module, options)));
      EXPECT_EQ(llvm::range_size(module->getOps<ReussirIFRTBytecodeOp>()), 1u);
    }
  }
}

TEST_F(ReussirTest, PjrtDonationSoundnessRegressions) {
  load(*context);
  using D = PjrtDonationAnalysis::Decision;
  std::string src = program(0), ir = R"mlir(func.func private @keep(!R)
func.func private @mk(%h: memref<4xf32>, %c: i1) -> (!R, !R) { %f = reussir.array.to_device %h : memref<4xf32> -> !R %g = scf.if %c -> !R { scf.yield %f : !R } else { scf.yield %f : !R } reussir.rc.inc(%g : !R) return %f, %g : !R, !R }
func.func @if_desc(%a: !R, %c: i1, %d: memref<4xf32>) -> !R attributes {ifrt.function} { %b = scf.if %c -> !R { scf.yield %a : !R } else { scf.yield %a : !R } %v = reussir.array.to_ifrt %a $K reussir.array.to_host %b into %d : !R, memref<4xf32> reussir.rc.dec(%a : !R) return %r : !R }
func.func @if_sib(%a: !R, %c: i1, %d: memref<4xf32>) -> !R attributes {ifrt.function} { %x = scf.if %c -> !R { scf.yield %a : !R } else { scf.yield %a : !R } %y = scf.if %c -> !R { scf.yield %a : !R } else { scf.yield %a : !R } %v = reussir.array.to_ifrt %x $K reussir.array.to_host %y into %d : !R, memref<4xf32> reussir.rc.dec(%x : !R) return %r : !R }
func.func @cf_desc(%a: !R, %d: memref<4xf32>) -> !R attributes {ifrt.function} { cf.br ^b(%a : !R)
^b(%b: !R): %v = reussir.array.to_ifrt %a $K reussir.array.to_host %b into %d : !R, memref<4xf32> reussir.rc.dec(%a : !R) return %r : !R }
func.func @g_multi_yield(%h: memref<4xf32>, %c: i1) -> !R attributes {ifrt.function} { %f = reussir.array.to_device %h : memref<4xf32> -> !R %a, %b = scf.if %c -> (!R, !R) { scf.yield %f, %f : !R, !R } else { scf.yield %f, %f : !R, !R } func.call @keep(%b) : (!R) -> () %v = reussir.array.to_ifrt %a $K reussir.rc.dec(%a : !R) return %r : !R }
func.func @g_interproc(%h: memref<4xf32>, %c: i1) -> !R attributes {ifrt.function} { %a, %b = func.call @mk(%h, %c) : (memref<4xf32>, i1) -> (!R, !R) %v = reussir.array.to_ifrt %a $K reussir.rc.dec(%a : !R) reussir.rc.dec(%r : !R) return %b : !R }
func.func @cfg_loop_if(%a: !R, %c: i1, %g: i1, %d: memref<4xf32>) attributes {ifrt.function} { cf.br ^h
^h: reussir.array.to_host %a into %d : !R, memref<4xf32> cf.br ^b
^b: scf.if %c { %v = reussir.array.to_ifrt %a $K reussir.rc.dec(%r : !R) } cf.cond_br %g, ^h, ^e
^e: reussir.rc.dec(%a : !R) return }
func.func @anc_retain(%h: memref<4xf32>, %c: i1) -> !R attributes {ifrt.function} { %z = arith.constant 0 : index %u = arith.constant 1 : index %a = reussir.array.to_device %h : memref<4xf32> -> !R %w = scf.for %i = %z to %u step %u iter_args(%acc = %a) -> !R { %b = scf.if %c -> !R { scf.yield %acc : !R } else { %t = reussir.array.to_device %h : memref<4xf32> -> !R scf.yield %t : !R } %v = reussir.array.to_ifrt %b $K reussir.rc.dec(%r : !R) scf.if %c { reussir.rc.inc(%acc : !R) } reussir.rc.dec(%b : !R) scf.yield %acc : !R } return %w : !R }
func.func @while_cap(%a: !R, %c: i1) -> !R attributes {ifrt.function} { %w = scf.while (%s = %a) : (!R) -> !R { scf.condition(%c) %a : !R } do {
^b(%x: !R): %v = reussir.array.to_ifrt %x $K reussir.rc.dec(%x : !R) scf.yield %r : !R } return %w : !R })mlir";
  for (size_t p; (p = ir.find("$K")) != std::string::npos;)
    ir.replace(
        p, 2,
        R"( : !R -> !I %o, %k = ifrt.Call @kernel::@main(%v) on devices [0] : (!I) -> !I %r = reussir.array.from_ifrt %o : !I -> !R )");
  auto mod = parse(src.insert(src.find("module @kernel"), ir));
  ASSERT_TRUE(mod && mlir::succeeded(prepare(*mod)));
  PjrtDonationAnalysis analysis(*mod);
  unsigned seen = 0;
  mod->walk([&](ReussirPJRTJitCallOp call) {
    auto fn = call->getParentOfType<mlir::func::FuncOp>().getSymName();
    auto want = fn.starts_with("g_") ? D::Guarded : D::Forbidden;
    auto v = call.getInputs()[0].getDefiningOp<ReussirArrayToIfrtOp>();
    EXPECT_EQ(analysis.analyze(v.getArray(), call), want) << fn.str();
    ++seen;
  });
  EXPECT_EQ(seen, 8u);
}

} // namespace reussir
#endif
