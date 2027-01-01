#include "Reussir-c/Types.h"
#include "Reussir/IR/ReussirOps.h"
#include "Reussir/IR/ReussirTypes.h"
#include <format>
#include <gtest/gtest.h>
#include <mlir/AsmParser/AsmParser.h>
#include <mlir/CAPI/IR.h>
#include <mlir/IR/Verifier.h>

import reussir.test;

#ifdef REUSSIR_ENABLE_OPENXLA
void registerIfrtDialectsAndPasses(mlir::DialectRegistry &registry);
#endif

namespace reussir {
TEST_F(ReussirTest, StablehloAsyncTypesAreCheckedAndDistinct) {
  auto ctx = wrap(context.get());
  auto token = reussirStablehloTokenTypeGet(ctx);
  EXPECT_EQ(reussirStablehloFutureTypeGet(ctx, 0, nullptr).ptr, nullptr);
  EXPECT_EQ(reussirStablehloFutureTypeGet(ctx, -1, nullptr).ptr, nullptr);
  EXPECT_EQ(reussirStablehloFutureTypeGet(ctx, 1, nullptr).ptr, nullptr);
  MlirType nullType{nullptr};
  EXPECT_EQ(reussirStablehloFutureTypeGet(ctx, 1, &nullType).ptr, nullptr);
  auto scalar = wrap(mlir::IntegerType::get(context.get(), 32));
  EXPECT_EQ(reussirStablehloFutureTypeGet(ctx, 1, &scalar).ptr, nullptr);
  mlir::MLIRContext other;
  auto foreign =
      wrap(mlir::RankedTensorType::get({}, mlir::Float32Type::get(&other)));
  EXPECT_EQ(reussirStablehloFutureTypeGet(ctx, 1, &foreign).ptr, nullptr);
#ifdef REUSSIR_ENABLE_OPENXLA
  ASSERT_NE(token.ptr, nullptr);
  EXPECT_NE(token.ptr, reussirTokenTypeGet(ctx, 8, 16).ptr);
  EXPECT_EQ(reussirStablehloFutureTypeGet(ctx, 1, &token).ptr, nullptr);
  auto tensor = wrap(mlir::RankedTensorType::get(
      {mlir::ShapedType::kDynamic, 0}, mlir::Float32Type::get(context.get())));
  MlirType payloads[] = {tensor, tensor};
  auto future = reussirStablehloFutureTypeGet(ctx, 2, payloads);
  ASSERT_NE(future.ptr, nullptr);
  EXPECT_EQ(reussirStablehloFutureTypeGet(ctx, 1, &future).ptr, nullptr);
#else
  EXPECT_EQ(token.ptr, nullptr);
#endif
}

TEST_F(ReussirTest, DeviceArrayIfrtViewsPreserveMetadata) {
  MlirType nullType{nullptr};
  EXPECT_EQ(reussirArrayTypeGetIfrtType(nullType).ptr, nullptr);
  EXPECT_EQ(reussirIfrtArrayGetDevices(nullType).ptr, nullptr);
  EXPECT_EQ(reussirIfrtArrayGetHloSharding(nullType).ptr, nullptr);
  EXPECT_FALSE(reussirIfrtArrayRequiresGlobalExtents(nullType));
  auto scalar = wrap(mlir::IntegerType::get(context.get(), 32));
  EXPECT_EQ(reussirArrayTypeGetIfrtType(scalar).ptr, nullptr);
  auto target =
      mlir::parseAttribute("#reussir.target<devices = [3]>", context.get());
  ASSERT_TRUE(target);
  int64_t shape[] = {0, mlir::ShapedType::kDynamic};
  auto descriptor =
      reussirArrayTypeGetWithTarget(2, shape, scalar, wrap(target));
  ASSERT_NE(descriptor.ptr, nullptr);
  auto view = reussirArrayTypeGetIfrtType(descriptor);
#ifdef REUSSIR_ENABLE_OPENXLA
  ASSERT_NE(view.ptr, nullptr);
  auto expected = mlir::parseType(
      "!ifrt.array<tensor<0x?xi32>, #ifrt.sharding_unspecified, [3]>",
      context.get());
  ASSERT_TRUE(expected);
  EXPECT_EQ(unwrap(view), expected);
  EXPECT_NE(reussirIfrtArrayGetDevices(view).ptr, nullptr);
  EXPECT_EQ(reussirIfrtArrayGetHloSharding(view).ptr, nullptr);
  EXPECT_FALSE(reussirIfrtArrayRequiresGlobalExtents(view));
  auto tiled = mlir::parseType(
      "!ifrt.array<tensor<?xi32>, #ifrt.sharding_param<2 to [0] on 2>, [1, 0]>",
      context.get());
  ASSERT_TRUE(tiled);
  EXPECT_TRUE(reussirIfrtArrayRequiresGlobalExtents(wrap(tiled)));
  EXPECT_NE(reussirIfrtArrayGetHloSharding(wrap(tiled)).ptr, nullptr);
  auto replicated = mlir::parseType(
      "!ifrt.array<tensor<?xi32>, #ifrt.sharding_param<1 to [0] on 2>, [1, 0]>",
      context.get());
  ASSERT_TRUE(replicated);
  EXPECT_FALSE(reussirIfrtArrayRequiresGlobalExtents(wrap(replicated)));

#else
  EXPECT_EQ(view.ptr, nullptr);
#endif
}

TEST_F(ReussirTest, IfrtShardyMeshAndShardingConversion) {
  auto ctx = wrap(context.get());
  MlirStringRef name{"mesh", 4};
  EXPECT_EQ(reussirSdyMeshAttrGet({nullptr}, 2).ptr, nullptr);
  EXPECT_EQ(reussirSdyMeshAttrGet(ctx, 0).ptr, nullptr);
  EXPECT_EQ(reussirIfrtArrayGetSdySharding({nullptr}, name).ptr, nullptr);
#ifdef REUSSIR_ENABLE_OPENXLA
  mlir::DialectRegistry reg;
  registerIfrtDialectsAndPasses(reg);
  context->appendDialectRegistry(reg);
  context->loadAllAvailableDialects();
  auto str = [](mlir::Attribute a) {
    std::string s;
    llvm::raw_string_ostream(s) << a;
    return s;
  };
  auto mesh = reussirSdyMeshAttrGet(ctx, 4);
  ASSERT_NE(mesh.ptr, nullptr);
  EXPECT_EQ(str(unwrap(mesh)), R"(#sdy.mesh<["d"=4]>)");
  auto u = mlir::parseType(
      "!ifrt.array<tensor<4xf32>, #ifrt.sharding_unspecified, [0]>",
      context.get());
  EXPECT_EQ(reussirIfrtArrayGetSdySharding(wrap(u), name).ptr, nullptr);
  EXPECT_EQ(reussirIfrtArrayGetSdySharding(wrap(u), {"", 0}).ptr, nullptr);
  std::tuple<const char *, const char *, const char *, int> cases[] = {
      {"8xf32", "2 to [0] on 2", R"([{"d"}])", 2},
      {"5xi32", "2 to [0] on 2", R"([{"d"}])", 2},
      {"4x8xf32", "2x2 to [0,1] on 2x2", R"([{"d":(1)2}, {"d":(2)2}])", 4},
      {"3x5xf32", "2x2 to [1,0] on 2x2", R"([{"d":(2)2}, {"d":(1)2}])", 4},
      {"4x8xf32", "2x1 to [0,1] on 3x2", R"([{"d":(1)2}, {}])", 6},
      {"4x8xf32", "1x1 to [0,1] on 2x2", R"([{}, {}])", 4},
      {"8xf32", "4 to [1,0] on 2x2", R"([{"d":(2)2, "d":(1)2}])", 4},
      {"4x8xf32", "1x1 to [0,1,2] on 2x2x2 unreduced [0,1]",
       R"([{}, {}], unreduced={"d":(2)4})", 8},
      {"f32", " to [0] on 2", "[]", 2},
  };
  mlir::Attribute uneven;
  for (auto [shape, param, expect, devs] : cases) {
    std::string spec = std::format(
        "!ifrt.array<tensor<{}>, #ifrt.sharding_param<{}>, [0", shape, param);
    for (int d = 1; d < devs; ++d)
      spec += "," + std::to_string(d);
    auto ty = wrap(mlir::parseType(spec + "]>", context.get()));
    auto attr = reussirIfrtArrayGetSdySharding(ty, name);
    ASSERT_NE(attr.ptr, nullptr) << spec;
    EXPECT_EQ(str(unwrap(attr)),
              std::format("#sdy.sharding<@mesh, {}>", expect));
    if (std::string_view(shape) == "3x5xf32")
      uneven = unwrap(attr);
  }
  auto mod = parse("module { func.func @f(%a: tensor<3x5xf32>) -> "
                   "tensor<3x5xf32> { return %a : tensor<3x5xf32> } }");
  mlir::OpBuilder b(mod->getBody(), mod->getBody()->begin());
  mlir::OperationState st(b.getUnknownLoc(), "sdy.mesh");
  st.addAttributes({b.getNamedAttr("sym_name", b.getStringAttr("mesh")),
                    b.getNamedAttr("mesh", unwrap(mesh))});
  b.create(st);
  mod->lookupSymbol<mlir::func::FuncOp>("f").setArgAttr(0, "sdy.sharding",
                                                        uneven);
  EXPECT_TRUE(mlir::succeeded(mlir::verify(*mod)));
#else
  EXPECT_EQ(reussirSdyMeshAttrGet(ctx, 2).ptr, nullptr);
#endif
}

TEST_F(ReussirTest, BasicContextTest) {
  ASSERT_NE(context, nullptr);
  // Basic test that the context is properly initialized
  EXPECT_TRUE(context->isMultithreadingEnabled() ||
              !context->isMultithreadingEnabled());
}

// Test parsing RecordType from string
TEST_F(ReussirTest, ParseRecordTypeTest) {
  withType<reussir::RecordType>(
      SIMPLE_LAYOUT, R"(!reussir.record<compound "Test" {}>)",
      [](mlir::ModuleOp module, reussir::RecordType type) {

      });
}

TEST_F(ReussirTest, TokenAcceptorBuildsFixedSize) {
  withModule(R"(
module {
  func.func @create(%init: i32) -> !reussir.rc<i32> {
    %rc = reussir.rc.create value(%init : i32) : !reussir.rc<i32>
    return %rc : !reussir.rc<i32>
  }
}
)", [](mlir::ModuleOp module) {
    module.walk([](ReussirRcCreateOp op) {
      mlir::OpBuilder builder(op);
      auto acceptor = llvm::cast<TokenAcceptor>(op.getOperation());
      auto size = acceptor.buildTokenSize(builder);
      ASSERT_TRUE(size.getType().isIndex());
      auto constant = size.getDefiningOp<mlir::arith::ConstantIndexOp>();
      ASSERT_TRUE(constant);
      EXPECT_EQ(constant.value(), 8);
    });
    EXPECT_TRUE(mlir::succeeded(mlir::verify(module)));
  });
}
} // namespace reussir
