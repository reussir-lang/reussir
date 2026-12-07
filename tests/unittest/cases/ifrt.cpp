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
/// This file tests IFRT bridges and JIT kernel packaging.
///
//===----------------------------------------------------------------------===//

#ifdef REUSSIR_ENABLE_OPENXLA
#include "Reussir/Conversion/BasicOpsLowering.h"
#include "Reussir/Conversion/OpenXLATarget.h"
#include "Reussir/Conversion/Passes.h"
#include "Reussir/Conversion/TypeConverter.h"
#include "Reussir/IR/ReussirOps.h"
#include <gtest/gtest.h>
#include <llvm/ADT/StringExtras.h>
#include <llvm/Support/BLAKE3.h>
#include <mlir/AsmParser/AsmParser.h>
#include <mlir/Dialect/LLVMIR/LLVMDialect.h>
#include <mlir/IR/Diagnostics.h>
#include <mlir/IR/Verifier.h>
#include <mlir/Parser/Parser.h>
#include <mlir/Pass/PassManager.h>
#include <mlir/Transforms/Passes.h>

import reussir.test;

void registerIfrtDialectsAndPasses(mlir::DialectRegistry &registry);

namespace reussir {
TEST_F(ReussirTest, KernelAsyncTypesStayInternal) {
  mlir::DialectRegistry registry;
  registerIfrtDialectsAndPasses(registry);
  context->appendDialectRegistry(registry);
  context->loadAllAvailableDialects();
  auto module = parse(R"mlir(
    module {
      func.func @main(%arg: tensor<f32>) -> tensor<f32> { return %arg : tensor<f32> }
      func.func private @token(%t: !stablehlo.token) -> !stablehlo.token {
        return %t : !stablehlo.token
      }
      func.func private @future(%f: !stablehlo.future<tensor<?x0xf32>, tensor<i32>>) -> !stablehlo.future<tensor<?x0xf32>, tensor<i32>> {
        return %f : !stablehlo.future<tensor<?x0xf32>, tensor<i32>>
      }
    }
  )mlir");
  ASSERT_TRUE(module);
  EXPECT_TRUE(mlir::succeeded(verifyIfrtKernelModule(*module)));
  mlir::ScopedDiagnosticHandler silence(
      context.get(), [](mlir::Diagnostic &) { return mlir::success(); });
  auto helper = module->lookupSymbol<mlir::func::FuncOp>("token");
  helper.setPublic();
  EXPECT_TRUE(mlir::failed(verifyIfrtKernelModule(*module)));
  helper.setPrivate();
  helper.setType(mlir::FunctionType::get(
      context.get(),
      {mlir::OpaqueType::get(mlir::StringAttr::get(context.get(), "stablehlo"),
                             "token")},
      {}));
  EXPECT_TRUE(mlir::failed(verifyIfrtKernelModule(*module)));
}

TEST_F(ReussirTest, AsyncSliceRequiresAnIsolatedSingleOperation) {
  mlir::DialectRegistry registry;
  registerIfrtDialectsAndPasses(registry);
  context->appendDialectRegistry(registry);
  context->loadAllAvailableDialects();
  const std::string source = R"mlir(
    module {
      func.func @main(%x: tensor<4xf32>, %i: tensor<i32>) -> tensor<2xf32> {
        %f = "stablehlo.async_start"(%x, %i) ({
          ^bb0(%arg: tensor<4xf32>, %index: tensor<i32>):
          %slice = "stablehlo.dynamic_slice"(%arg, %index) {slice_sizes = array<i64: 2>} : (tensor<4xf32>, tensor<i32>) -> tensor<2xf32>
          "stablehlo.return"(%slice) : (tensor<2xf32>) -> ()
        }) : (tensor<4xf32>, tensor<i32>) -> !stablehlo.future<tensor<2xf32>>
        %out = "stablehlo.async_done"(%f) : (!stablehlo.future<tensor<2xf32>>) -> tensor<2xf32>
        return %out : tensor<2xf32>
      }
    }
  )mlir";
  auto module = parse(source);
  ASSERT_TRUE(module);
  EXPECT_TRUE(mlir::succeeded(mlir::verify(*module)));
  EXPECT_TRUE(mlir::succeeded(verifyIfrtKernelModule(*module)));
  mlir::ScopedDiagnosticHandler silence(
      context.get(), [](mlir::Diagnostic &) { return mlir::success(); });
  auto escaped = source;
  escaped.replace(escaped.find("(%arg, %index)"), 14, "(%x, %index)");
  EXPECT_FALSE(mlir::parseSourceString<mlir::ModuleOp>(escaped, context.get()));
  auto extra = source;
  extra.insert(extra.find("\"stablehlo.return\""),
               "%extra = \"stablehlo.negate\"(%slice) : (tensor<2xf32>) -> "
               "tensor<2xf32>\n");
  EXPECT_FALSE(mlir::parseSourceString<mlir::ModuleOp>(extra, context.get()));
  EXPECT_FALSE(mlir::parseSourceString<mlir::ModuleOp>(R"mlir(
    module {
      func.func private @done(%f: !stablehlo.future<tensor<f32>, tensor<i32>>) -> tensor<f32> {
        %x = "stablehlo.async_done"(%f) : (!stablehlo.future<tensor<f32>, tensor<i32>>) -> tensor<f32>
        return %x : tensor<f32>
      }
    }
  )mlir",
                                                       context.get()));
}

TEST_F(ReussirTest, HostTransferShardingUsesMeshPermutationAndReplicas) {
  mlir::DialectRegistry registry;
  registerIfrtDialectsAndPasses(registry);
  context->appendDialectRegistry(registry);
  context->loadAllAvailableDialects();
  auto shape = mlir::RankedTensorType::get(
      {3, 5}, mlir::Float32Type::get(context.get()));
  auto loc = mlir::UnknownLoc::get(context.get());
  auto tiled = mlir::parseAttribute("#ifrt.sharding_param<2x2 to [1,0] on 2x2>",
                                    context.get());
  auto shards = getPjrtTransferSharding(tiled, shape, {3, 1, 2, 0}, loc);
  ASSERT_TRUE(mlir::succeeded(shards));
  EXPECT_EQ(shards->dimShards, (llvm::SmallVector<int64_t>{2, 2}));
  ASSERT_EQ(shards->coordinates.size(), 4u);
  EXPECT_EQ(shards->coordinates[0], (llvm::SmallVector<int64_t>{0, 0}));
  EXPECT_EQ(shards->coordinates[1], (llvm::SmallVector<int64_t>{1, 0}));
  EXPECT_EQ(shards->coordinates[2], (llvm::SmallVector<int64_t>{0, 1}));
  EXPECT_EQ(shards->coordinates[3], (llvm::SmallVector<int64_t>{1, 1}));
  auto replicated = mlir::parseAttribute(
      "#ifrt.sharding_param<2x1 to [1,0] on 2x2>", context.get());
  shards = getPjrtTransferSharding(replicated, shape, {3, 1, 2, 0}, loc);
  ASSERT_TRUE(mlir::succeeded(shards));
  EXPECT_EQ(shards->coordinates[0], shards->coordinates[2]);
  EXPECT_EQ(shards->coordinates[1], shards->coordinates[3]);
  EXPECT_NE(shards->coordinates[0], shards->coordinates[1]);
}

TEST_F(ReussirTest, IfrtArrayDescriptorTypeConversion) {
  mlir::DialectRegistry registry;
  registerIfrtDialectsAndPasses(registry);
  context->appendDialectRegistry(registry);
  context->loadAllAvailableDialects();
  auto module = parse(R"mlir(
    #s = #ifrt.sharding_param<1 to [0] on 1>
    #m = #ifrt.sharding_param<2 to [0] on 2>
    module {
      func.func private @arrays(
        !ifrt.array<tensor<8xf32>, #s, [0]>,
        !ifrt.array<tensor<8xf32>, #m, [3, 1]>,
        !ifrt.array<tensor<?xf32>, #s, [0]>, !ifrt.control, i32)
    }
  )mlir");
  ASSERT_TRUE(module);
  mlir::LLVMTypeConverter converter(context.get(),
                                    getReussirToLLVMOptions(*module));
  populateReussirToLLVMTypeConversions(converter);
  auto args = module->lookupSymbol<mlir::func::FuncOp>("arrays").getArgumentTypes();
  auto pointer = mlir::LLVM::LLVMPointerType::get(context.get());
  for (auto type : args.take_front(3))
    EXPECT_EQ(converter.convertType(type), pointer);
  EXPECT_TRUE(converter.convertType(args[3]).isInteger(1));
  EXPECT_EQ(converter.convertType(args.back()), args.back());
}

TEST_F(ReussirTest, IfrtBridgeMetadataTokensAndEffects) {
  mlir::DialectRegistry registry;
  registerIfrtDialectsAndPasses(registry);
  context->appendDialectRegistry(registry);
  context->loadAllAvailableDialects();
  withModule(
      R"mlir(
    #s = #ifrt.sharding_param<1 to [0] on 1>
    #m = #ifrt.sharding_param<1x2 to [0] on 2>
    !I = !ifrt.array<tensor<8xf32>, #s, [0]>
    !D = !ifrt.array<tensor<?x8xf32>, #m, [3, 1]>
    !R = !reussir.rc<!reussir.array<8 x f32, #reussir.target<devices = [0], sharding = #s>>>
    !RD = !reussir.rc<!reussir.array<? x 8 x f32, #reussir.target<devices = [3, 1], sharding = #m>> atomic>
    module attributes {dlti.dl_spec = #dlti.dl_spec<#dlti.dl_entry<i64, dense<64> : vector<2xi64>>>} {
      ifrt.LoadedExecutable @kernel on devices [0, 1, 3] : (!I) -> (!I, !D)
      func.func @bridge(%input: !R) -> (!R, !RD) attributes {ifrt.function} {
        %view = reussir.array.to_ifrt %input : !R -> !I
        %a, %b, %done = ifrt.CallLoadedExecutable @kernel(%view) : (!I) -> (!I, !D)
        %ra = reussir.array.from_ifrt %a : !I -> !R
        %rb = reussir.array.from_ifrt %b : !D -> !RD
        return %ra, %rb : !R, !RD
      }
    }
  )mlir",
      [](mlir::ModuleOp module) {
        llvm::SmallVector<uint64_t> sizes;
        module.walk([&](ReussirArrayFromIfrtOp op) {
          auto acceptor = llvm::cast<TokenAcceptor>(op.getOperation());
          EXPECT_TRUE(acceptor.shouldAcceptToken());
          EXPECT_FALSE(acceptor.hasToken());
          auto type = acceptor.getTokenType();
          EXPECT_FALSE(type.isDynamicSize());
          EXPECT_EQ(type.getAlign(), 8u);
          sizes.push_back(type.getSize());
          mlir::OpBuilder builder(op);
          auto size = acceptor.buildTokenSize(builder)
                          .getDefiningOp<mlir::arith::ConstantIndexOp>();
          ASSERT_TRUE(size);
          EXPECT_EQ(size.value(), type.getSize());
          auto token = ReussirTokenAllocOp::create(builder, op.getLoc(), type,
                                                   mlir::Value{});
          acceptor.assignToken(token);
          EXPECT_TRUE(acceptor.hasToken());
          EXPECT_TRUE(mlir::succeeded(mlir::verify(module)));
          EXPECT_EQ(acceptor.removeToken(), token.getResult());
          EXPECT_FALSE(acceptor.hasToken());
          token.erase();
        });
        EXPECT_EQ(sizes, (llvm::SmallVector<uint64_t>{24, 40}));
        unsigned bridges = 0;
        module.walk([&](mlir::Operation *op) {
          if (!llvm::isa<ReussirArrayToIfrtOp, ReussirArrayFromIfrtOp>(op))
            return;
          EXPECT_FALSE(mlir::isSpeculatable(op));
          EXPECT_FALSE(mlir::isMemoryEffectFree(op));
          ++bridges;
        });
        EXPECT_EQ(bridges, 3u);
        EXPECT_TRUE(mlir::succeeded(mlir::verify(module)));
      });
}

namespace {
constexpr llvm::StringLiteral jitSource = R"mlir(
  #s = #ifrt.sharding_param<1 to [0] on 1>
  !I = !ifrt.array<tensor<8xf32>, #s, [0]>
  module {
    func.func @host(%input: !I {ifrt.donated, test.arg}) -> !I attributes {ifrt.function, test.function} {
      %a, %ready = ifrt.Call @first::@main(%input) on devices [0] : (!I) -> !I
      %b, %done = ifrt.Call @second::@main(%a) after %ready on devices [0] : (!I) -> !I
      return %b : !I
    }
    func.func @empty() attributes {ifrt.function} {
      return
    }
    module @first attributes {sym_visibility = "private"} {
      func.func @main(%arg: tensor<8xf32> loc("kernel.rr":2:10)) -> tensor<8xf32> {
        return %arg : tensor<8xf32> loc("kernel.rr":3:5)
      } loc("kernel.rr":2:1)
    } loc("kernel.rr":1:1)
    module @second attributes {sym_visibility = "private"} {
      func.func @main(%arg: tensor<8xf32> loc("kernel.rr":2:10)) -> tensor<8xf32> {
        return %arg : tensor<8xf32> loc("kernel.rr":3:5)
      } loc("kernel.rr":2:1)
    } loc("kernel.rr":1:1)
  }
)mlir";

mlir::LogicalResult packageKernels(mlir::ModuleOp module) {
  mlir::PassManager pm(module.getContext());
  pm.addPass(createReussirIFRTJustInTimeTransformPass());
  pm.addPass(mlir::createSymbolDCEPass());
  return pm.run(module);
}
} // namespace

TEST_F(ReussirTest, IfrtKernelOptimizationIsOptionalBeforeSerialization) {
  mlir::DialectRegistry registry;
  registerIfrtDialectsAndPasses(registry);
  context->appendDialectRegistry(registry);
  context->loadAllAvailableDialects();
  // Integer addition avoids floating-point signed-zero qualifications. Check
  // every payload: serialization may retain distinct kernel symbol locations.
  std::string source = jitSource.str();
  for (size_t pos = 0; (pos = source.find("f32", pos)) != std::string::npos;)
    source.replace(pos, 3, "i32");
  const std::string original = "return %arg : tensor<8xi32>";
  const std::string replacement = R"mlir(
        %zero = stablehlo.constant dense<0> : tensor<8xi32>
        %sum = stablehlo.add %arg, %zero : tensor<8xi32>
        return %sum : tensor<8xi32>)mlir";
  for (size_t pos = 0;
       (pos = source.find(original, pos)) != std::string::npos;) {
    source.replace(pos, original.size(), replacement);
    pos += replacement.size();
  }
  for (bool prepare : {false, true}) {
    for (bool optimize : {false, true}) {
      SCOPED_TRACE(prepare ? "prepare" : "direct JIT");
      SCOPED_TRACE(optimize ? "optimized" : "unoptimized");
      auto module = parse(source);
      ASSERT_TRUE(module);
      mlir::PassManager pm(context.get());
      if (prepare) {
        ReussirPreparePjrtPassOptions options;
        options.optimizeKernels = optimize;
        pm.addPass(createReussirPreparePjrtPass(options));
      } else {
        ReussirIFRTJustInTimeTransformPassOptions options;
        options.optimizeKernels = optimize;
        pm.addPass(createReussirIFRTJustInTimeTransformPass(options));
      }
      ASSERT_TRUE(mlir::succeeded(pm.run(*module)));
      auto payloads = module->getOps<ReussirIFRTBytecodeOp>();
      ASSERT_FALSE(payloads.empty());
      for (auto code : payloads) {
        EXPECT_TRUE(mlir::succeeded(code.verify()));
        auto kernel = mlir::parseSourceString<mlir::ModuleOp>(
            code.getBytecode(), context.get());
        ASSERT_TRUE(kernel);
        EXPECT_TRUE(mlir::succeeded(mlir::verify(*kernel)));
        unsigned additions = 0;
        kernel->walk([&](mlir::Operation *op) {
          additions += op->getName().getStringRef() == "stablehlo.add";
        });
        EXPECT_EQ(additions, optimize ? 0u : 1u);
      }
      if (!prepare) {
        // Optimization belongs to the detached payload, not the host's source
        // module. Source kernels remain intact until the separate symbol DCE.
        unsigned sourceAdditions = 0;
        module->walk([&](mlir::Operation *op) {
          sourceAdditions += op->getName().getStringRef() == "stablehlo.add";
        });
        EXPECT_EQ(sourceAdditions, 2u);
      }
    }
  }
}

TEST_F(ReussirTest, IfrtBytecodeGlobalPreservesPayload) {
  mlir::DialectRegistry registry;
  registerIfrtDialectsAndPasses(registry);
  registerReussirBasicOpsLoweringInterface(registry);
  context->appendDialectRegistry(registry);
  context->loadAllAvailableDialects();
  auto module = parse(jitSource);
  ASSERT_TRUE(module);
  ASSERT_TRUE(mlir::succeeded(packageKernels(*module)));
  auto code = *module->getOps<ReussirIFRTBytecodeOp>().begin();
  auto name = code.getSymName().str();
  auto bytes = code.getBytecodeAttr();
  auto checksum = code.getChecksumAttr();
  module->lookupSymbol<mlir::func::FuncOp>("host").erase();
  module->lookupSymbol<mlir::func::FuncOp>("empty").erase();
  mlir::PassManager pm(context.get());
  pm.addPass(createReussirConvertToLLVMPass());
  ASSERT_TRUE(mlir::succeeded(pm.run(*module)));
  auto global = module->lookupSymbol<mlir::LLVM::GlobalOp>(name);
  ASSERT_TRUE(global);
  EXPECT_TRUE(global.getConstant());
  auto type = llvm::cast<mlir::LLVM::LLVMStructType>(global.getGlobalType());
  EXPECT_EQ(llvm::cast<mlir::LLVM::LLVMArrayType>(type.getBody()[1])
                .getNumElements(), bytes.size());
  EXPECT_EQ(llvm::cast<mlir::LLVM::LLVMArrayType>(type.getBody()[0])
                .getNumElements(), 64u);
  auto constants = llvm::to_vector(global.getInitializerRegion().front()
                                      .getOps<mlir::LLVM::ConstantOp>());
  ASSERT_EQ(constants.size(), 2u);
  for (auto [op, expected] : llvm::zip_equal(
           constants, llvm::ArrayRef<mlir::StringAttr>{bytes, checksum})) {
    std::string actual;
    for (auto byte : llvm::cast<mlir::DenseIntElementsAttr>(op.getValue())
                         .getValues<llvm::APInt>())
      actual.push_back(byte.getZExtValue());
    EXPECT_EQ(actual, expected.getValue());
  }
  EXPECT_TRUE(module->getOps<ReussirIFRTBytecodeOp>().empty());
  EXPECT_TRUE(mlir::succeeded(mlir::verify(*module)));
}

TEST_F(ReussirTest, IfrtJitBytecodeRoundTripAndDeduplication) {
  mlir::DialectRegistry registry;
  registerIfrtDialectsAndPasses(registry);
  context->appendDialectRegistry(registry);
  context->loadAllAvailableDialects();
  auto module = parse(jitSource);
  ASSERT_TRUE(module);
  ASSERT_TRUE(mlir::succeeded(packageKernels(*module)));
  EXPECT_TRUE(module->getOps<mlir::ModuleOp>().empty());
  auto codes = module->getOps<ReussirIFRTBytecodeOp>();
  ASSERT_EQ(llvm::range_size(codes), 1u);
  auto code = *codes.begin();
  llvm::BLAKE3 hash;
  hash.update(code.getBytecode());
  auto digest = hash.final();
  EXPECT_EQ(code.getChecksum(), llvm::toHex(digest, /*LowerCase=*/true));
  code.setChecksumAttr(mlir::StringAttr::get(context.get(), llvm::toHex(digest)));
  EXPECT_TRUE(mlir::succeeded(mlir::verify(*module)));
  code.setChecksumAttr(mlir::StringAttr::get(
      context.get(), llvm::toHex(digest, /*LowerCase=*/true)));
  auto kernel = mlir::parseSourceString<mlir::ModuleOp>(code.getBytecode(),
                                                        context.get());
  ASSERT_TRUE(kernel);
  auto main = kernel->lookupSymbol<mlir::func::FuncOp>("main");
  ASSERT_TRUE(main);
  EXPECT_TRUE(main.isPublic());
  EXPECT_FALSE(kernel->getSymName());
  EXPECT_EQ(kernel->getLoc(),
            mlir::FileLineColLoc::get(context.get(), "kernel.rr", 1, 1));
  EXPECT_EQ(main.getLoc(),
            mlir::FileLineColLoc::get(context.get(), "kernel.rr", 2, 1));
  EXPECT_EQ(main.getArgument(0).getLoc(),
            mlir::FileLineColLoc::get(context.get(), "kernel.rr", 2, 10));
  EXPECT_EQ(main.getBody().front().getTerminator()->getLoc(),
            mlir::FileLineColLoc::get(context.get(), "kernel.rr", 3, 5));
  auto host = module->lookupSymbol<mlir::func::FuncOp>("host");
  EXPECT_FALSE(host->hasAttr("ifrt.function"));
  EXPECT_FALSE(host.getArgAttr(0, "ifrt.donated"));
  EXPECT_TRUE(host->hasAttr("test.function"));
  EXPECT_TRUE(host.getArgAttr(0, "test.arg"));
  EXPECT_FALSE(module->lookupSymbol<mlir::func::FuncOp>("empty")
                   ->hasAttr("ifrt.function"));
  auto calls = llvm::to_vector(host.getOps<ReussirPJRTJitCallOp>());
  ASSERT_EQ(calls.size(), 2u);
  EXPECT_EQ(calls[0].getCalleeAttr(), calls[1].getCalleeAttr());
  ASSERT_TRUE(calls[0].getCompileOptions());
  EXPECT_FALSE(calls[0].getCompileOptions()->empty());
  EXPECT_EQ(calls[0].getCompileOptionsAttr(), calls[1].getCompileOptionsAttr());
  ASSERT_EQ(calls[1].getControlInputs().size(), 1u);
  EXPECT_EQ(calls[1].getControlInputs()[0], calls[0].getControlOutput());
  EXPECT_FALSE(mlir::isMemoryEffectFree(calls[0]));
  std::string printed;
  llvm::raw_string_ostream stream(printed);
  module->print(stream);
  ASSERT_TRUE(mlir::parseSourceString<mlir::ModuleOp>(printed, context.get()));
  EXPECT_TRUE(mlir::succeeded(packageKernels(*module)));
  EXPECT_EQ(llvm::range_size(module->getOps<ReussirIFRTBytecodeOp>()), 1u);

  // A conflicting user symbol must be uniqued once, even for identical kernels.
  auto collision = parse(jitSource);
  ASSERT_TRUE(collision);
  mlir::OpBuilder builder(context.get());
  builder.setInsertionPointToEnd(collision->getBody());
  mlir::func::FuncOp::create(builder, collision->getLoc(), code.getSymName(),
                             builder.getFunctionType({}, {}))
      .setPrivate();
  ASSERT_TRUE(mlir::succeeded(packageKernels(*collision)));
  auto uniqueCodes = collision->getOps<ReussirIFRTBytecodeOp>();
  ASSERT_EQ(llvm::range_size(uniqueCodes), 1u);
  EXPECT_NE((*uniqueCodes.begin()).getSymName(), code.getSymName());
}

TEST_F(ReussirTest, PreparePjrtRemovesSourceKernelsAndIsIdempotent) {
  mlir::DialectRegistry registry;
  registerIfrtDialectsAndPasses(registry);
  context->appendDialectRegistry(registry);
  context->loadAllAvailableDialects();
  auto module = parse(jitSource);
  ASSERT_TRUE(module);
  mlir::PassManager pm(context.get());
  pm.addPass(createReussirPreparePjrtPass());
  ASSERT_TRUE(mlir::succeeded(pm.run(*module)));
  EXPECT_TRUE(module->getOps<mlir::ModuleOp>().empty());
  EXPECT_EQ(llvm::range_size(module->getOps<ReussirIFRTBytecodeOp>()), 1u);
  auto host = module->lookupSymbol<mlir::func::FuncOp>("host");
  EXPECT_EQ(llvm::range_size(host.getOps<ReussirPJRTJitCallOp>()), 2u);
  EXPECT_FALSE(host->hasAttr("ifrt.function"));
  ASSERT_TRUE(mlir::succeeded(pm.run(*module)));
  EXPECT_EQ(llvm::range_size(module->getOps<ReussirIFRTBytecodeOp>()), 1u);
}

TEST_F(ReussirTest, IfrtJitCompileOptionsAreOptionalDefaults) {
  mlir::DialectRegistry registry;
  registerIfrtDialectsAndPasses(registry);
  context->appendDialectRegistry(registry);
  context->loadAllAvailableDialects();
  auto module = parse(R"mlir(
    #s = #ifrt.sharding_param<1 to [0] on 1>
    #r = #ifrt.sharding_param<1 to [0] on 2>
    !S = !ifrt.array<tensor<8xf32>, #s, [0]>
    !A = !ifrt.array<tensor<8xf32>, #r, [3, 1]>
    !B = !ifrt.array<tensor<8xf32>, #r, [1, 3]>
    module {
      func.func @single(%x: !S) -> !S attributes {ifrt.function} {
        %out, %done = ifrt.Call @kernel::@main(%x) on devices [0] : (!S) -> !S
        return %out : !S
      }
      func.func @partitioned(%x: !A) -> !A attributes {ifrt.function} {
        %out, %done = ifrt.Call @kernel::@main(%x) on devices [3, 1] : (!A) -> !A
        return %out : !A
      }
      func.func @reordered(%x: !B) -> !B attributes {ifrt.function} {
        %out, %done = ifrt.Call @kernel::@main(%x) on devices [1, 3] : (!B) -> !B
        return %out : !B
      }
      func.func @local(%x: !A) -> !A attributes {ifrt.function} {
        %out, %done = ifrt.Call @kernel::@main(%x) on devices [3, 1] {ifrt.local_view} : (!A) -> !A
        return %out : !A
      }
      module @kernel attributes {sym_visibility = "private"} {
        func.func @main(%arg: tensor<8xf32>) -> tensor<8xf32> {
          return %arg : tensor<8xf32>
        }
      }
    }
  )mlir");
  ASSERT_TRUE(module);
  ASSERT_TRUE(mlir::succeeded(packageKernels(*module)));
  ASSERT_EQ(llvm::range_size(module->getOps<ReussirIFRTBytecodeOp>()), 1u);
  llvm::SmallVector<ReussirPJRTJitCallOp> calls;
  module->walk([&](ReussirPJRTJitCallOp call) { calls.push_back(call); });
  ASSERT_EQ(calls.size(), 4u);
  for (auto call : calls) {
    EXPECT_EQ(call.getCalleeAttr(), calls[0].getCalleeAttr());
    ASSERT_TRUE(call.getCompileOptions());
    EXPECT_TRUE(mlir::succeeded(
        verifyPjrtCompileOptions(call, *call.getCompileOptions())));
  }
  for (unsigned i = 0; i < calls.size(); ++i)
    for (unsigned j = i + 1; j < calls.size(); ++j)
      EXPECT_NE(calls[i].getCompileOptions(), calls[j].getCompileOptions());

  auto options = calls[1].getCompileOptionsAttr();
  std::string diagnostic;
  mlir::ScopedDiagnosticHandler handler(context.get(),
                                        [&](mlir::Diagnostic &diag) {
                                          diagnostic = diag.str();
                                          return mlir::success();
                                        });
  calls[1].setCompileOptionsAttr(calls[2].getCompileOptionsAttr());
  EXPECT_TRUE(mlir::succeeded(mlir::verify(*module)));
  calls[1].setCompileOptionsAttr(calls[3].getCompileOptionsAttr());
  EXPECT_TRUE(mlir::succeeded(mlir::verify(*module)));
  calls[1].setCompileOptionsAttr(mlir::StringAttr::get(context.get(), "\x80"));
  EXPECT_TRUE(mlir::failed(mlir::verify(*module)));
  EXPECT_NE(diagnostic.find("serialized XLA CompileOptionsProto"),
            std::string::npos);
  calls[1].setCompileOptionsAttr(mlir::StringAttr::get(context.get(), ""));
  EXPECT_TRUE(mlir::succeeded(mlir::verify(*module)));
  calls[0].removeCompileOptionsAttr();
  calls[1].setCompileOptionsAttr(options);
  ASSERT_TRUE(mlir::succeeded(packageKernels(*module)));
  EXPECT_FALSE(calls[0].getCompileOptions());
  EXPECT_EQ(calls[1].getCompileOptionsAttr(), options);
  std::string printed;
  llvm::raw_string_ostream stream(printed);
  module->print(stream);
  auto roundTrip = parse(printed);
  ASSERT_TRUE(roundTrip);
  auto partitioned = roundTrip->lookupSymbol<mlir::func::FuncOp>("partitioned");
  auto roundTripCall = *partitioned.getOps<ReussirPJRTJitCallOp>().begin();
  EXPECT_EQ(roundTripCall.getCompileOptionsAttr(), options);
  auto single = roundTrip->lookupSymbol<mlir::func::FuncOp>("single");
  EXPECT_FALSE(
      (*single.getOps<ReussirPJRTJitCallOp>().begin()).getCompileOptions());
}

TEST_F(ReussirTest, IfrtJitCompileOptionsEnableShardyWhenMeshPresent) {
  mlir::DialectRegistry registry;
  registerIfrtDialectsAndPasses(registry);
  context->appendDialectRegistry(registry);
  context->loadAllAvailableDialects();
  auto module = parse(R"mlir(
    #s = #ifrt.sharding_param<2 to [0] on 2>
    #r = #ifrt.sharding_param<1 to [0] on 2>
    !A = !ifrt.array<tensor<8xf32>, #s, [1, 0]>
    !L = !ifrt.array<tensor<8xf32>, #r, [1, 0]>
    module {
      func.func @plain(%x: !A) -> !A attributes {ifrt.function} {
        %out, %done = ifrt.Call @plain_kernel::@main(%x) on devices [1, 0] : (!A) -> !A
        return %out : !A
      }
      func.func @shardy(%x: !A) -> !A attributes {ifrt.function} {
        %out, %done = ifrt.Call @shardy_kernel::@main(%x) on devices [1, 0] : (!A) -> !A
        return %out : !A
      }
      func.func @plain_local(%x: !L) -> !L attributes {ifrt.function} {
        %out, %done = ifrt.Call @plain_kernel::@main(%x) on devices [1, 0] {ifrt.local_view} : (!L) -> !L
        return %out : !L
      }
      func.func @shardy_local(%x: !L) -> !L attributes {ifrt.function} {
        %out, %done = ifrt.Call @shardy_kernel::@main(%x) on devices [1, 0] {ifrt.local_view} : (!L) -> !L
        return %out : !L
      }
      module @plain_kernel attributes {sym_visibility = "private"} {
        func.func @main(%arg: tensor<8xf32>) -> tensor<8xf32> {
          return %arg : tensor<8xf32>
        }
      }
      module @shardy_kernel attributes {sym_visibility = "private"} {
        sdy.mesh @mesh = <["x"=2]>
        func.func @main(%arg: tensor<8xf32> {sdy.sharding = #sdy.sharding<@mesh, [{"x"}]>})
            -> (tensor<8xf32> {sdy.sharding = #sdy.sharding<@mesh, [{"x"}]>}) {
          return %arg : tensor<8xf32>
        }
      }
    }
  )mlir");
  ASSERT_TRUE(module);
  ASSERT_TRUE(mlir::succeeded(packageKernels(*module)));
  ASSERT_EQ(llvm::range_size(module->getOps<ReussirIFRTBytecodeOp>()), 2u);
  auto callOf = [&](llvm::StringRef name) {
    auto fn = module->lookupSymbol<mlir::func::FuncOp>(name);
    return *fn.getOps<ReussirPJRTJitCallOp>().begin();
  };
  auto plain = callOf("plain");
  auto shardy = callOf("shardy");
  auto plainLocal = callOf("plain_local");
  auto shardyLocal = callOf("shardy_local");
  for (auto call : {plain, shardy, plainLocal, shardyLocal}) {
    ASSERT_TRUE(call.getCompileOptions());
    EXPECT_TRUE(mlir::succeeded(
        verifyPjrtCompileOptions(call, *call.getCompileOptions())));
  }
  EXPECT_NE(shardy.getCompileOptions(), plain.getCompileOptions());
  EXPECT_EQ(shardyLocal.getCompileOptions(), plainLocal.getCompileOptions());
  auto code =
      module->lookupSymbol<ReussirIFRTBytecodeOp>(shardy.getCalleeAttr());
  ASSERT_TRUE(code);
  auto kernel = mlir::parseSourceString<mlir::ModuleOp>(code.getBytecode(),
                                                        context.get());
  ASSERT_TRUE(kernel);
  EXPECT_TRUE(mlir::succeeded(mlir::verify(*kernel)));
  EXPECT_TRUE(mlir::succeeded(verifyIfrtKernelModule(*kernel)));
  bool hasMesh = false;
  kernel->walk([&](mlir::Operation *op) {
    hasMesh |= op->getName().getStringRef() == "sdy.mesh";
  });
  EXPECT_TRUE(hasMesh);
  auto main = kernel->lookupSymbol<mlir::func::FuncOp>("main");
  ASSERT_TRUE(main);
  EXPECT_TRUE(main.getArgAttr(0, "sdy.sharding"));
  EXPECT_TRUE(main.getResultAttr(0, "sdy.sharding"));
}

TEST_F(ReussirTest, IfrtJitFailureDoesNotPartiallyRewriteCalls) {
  mlir::DialectRegistry registry;
  registerIfrtDialectsAndPasses(registry);
  context->appendDialectRegistry(registry);
  context->loadAllAvailableDialects();
  std::string badKernel = jitSource.str();
  badKernel.insert(badKernel.rfind("return %arg"),
                   "%bad = arith.addf %arg, %arg : tensor<8xf32>\n");
  badKernel.replace(badKernel.rfind("return %arg"), 11, "return %bad");
  std::string badOptions = jitSource.str();
  badOptions.insert(
      badOptions.find(" : (!I)", badOptions.find("@second::@main")),
      " {ifrt.compile_options_key = \"external\"}");
  mlir::ScopedDiagnosticHandler handler(
      context.get(), [](mlir::Diagnostic &) { return mlir::success(); });
  for (const auto &source : {badKernel, badOptions}) {
    auto module = parse(source);
    ASSERT_TRUE(module);
    std::string before, after;
    llvm::raw_string_ostream beforeStream(before), afterStream(after);
    module->print(beforeStream);
    EXPECT_TRUE(mlir::failed(packageKernels(*module)));
    module->print(afterStream);
    EXPECT_EQ(before, after);
  }
}

TEST_F(ReussirTest, IfrtJitRejectsCorruptBytecodeAndMismatchedSignature) {
  mlir::DialectRegistry registry;
  registerIfrtDialectsAndPasses(registry);
  context->appendDialectRegistry(registry);
  context->loadAllAvailableDialects();
  auto module = parse(jitSource);
  ASSERT_TRUE(module);
  ASSERT_TRUE(mlir::succeeded(packageKernels(*module)));
  auto code = *module->getOps<ReussirIFRTBytecodeOp>().begin();
  auto checksum = code.getChecksumAttr();
  std::string corrupt = checksum.getValue().str();
  corrupt[0] = corrupt[0] == '0' ? '1' : '0';
  std::string diagnostic;
  mlir::ScopedDiagnosticHandler handler(context.get(),
                                        [&](mlir::Diagnostic &diag) {
                                          diagnostic = diag.str();
                                          return mlir::success();
                                        });
  code.setChecksumAttr(mlir::StringAttr::get(context.get(), corrupt));
  EXPECT_TRUE(mlir::failed(mlir::verify(*module)));
  EXPECT_NE(diagnostic.find("checksum does not match"), std::string::npos);
  code.setChecksumAttr(checksum);

  // Valid bytecode and a correct checksum are insufficient if @main disagrees.
  std::string source = jitSource.str();
  for (size_t pos = 0; (pos = source.find("8xf32", pos)) != std::string::npos;
       ++pos)
    source[pos] = '4';
  auto other = parse(source);
  ASSERT_TRUE(other);
  ASSERT_TRUE(mlir::succeeded(packageKernels(*other)));
  auto otherCode = *other->getOps<ReussirIFRTBytecodeOp>().begin();
  code.setBytecodeAttr(otherCode.getBytecodeAttr());
  code.setChecksumAttr(otherCode.getChecksumAttr());
  EXPECT_TRUE(mlir::failed(mlir::verify(*module)));
  EXPECT_NE(diagnostic.find("kernel_type does not match bytecode"),
            std::string::npos);
  code->setAttr("kernel_type", otherCode->getAttr("kernel_type"));
  EXPECT_TRUE(mlir::failed(mlir::verify(*module)));
  EXPECT_NE(diagnostic.find("must match the kernel signature"),
            std::string::npos);
}
} // namespace reussir
#endif
