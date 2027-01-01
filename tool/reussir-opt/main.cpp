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
/// This file implements the Reussir optimization driver.
///
//===----------------------------------------------------------------------===//

#include <mlir/Conversion/ConvertToLLVM/ToLLVMPass.h>
#include <mlir/Dialect/Arith/IR/ValueBoundsOpInterfaceImpl.h>
#include <mlir/IR/DialectRegistry.h>
#include <mlir/InitAllDialects.h>
#include <mlir/InitAllExtensions.h>
#include <mlir/InitAllPasses.h>
#include <mlir/Pass/PassRegistry.h>
#include <mlir/Tools/mlir-opt/MlirOptMain.h>

#include "Reussir/Conversion/BasicOpsLowering.h"
#include "Reussir/Conversion/Passes.h"
#include "Reussir/IR/ReussirDialect.h"
#include "Reussir/IR/ReussirTypes.h"
#include "Reussir/Transformation/Passes.h"

#include "Sync/Conversion/ConvertSyncToLLVM.h"
#include "Sync/Conversion/Passes.h"
#include "Sync/IR/SyncDialect.h"

#ifdef REUSSIR_ENABLE_RCGMP
#include "RCGMP/Conversion/ConvertRCGMPToSCF.h"
#include "RCGMP/IR/RCGMPDialect.h"
#endif

#ifdef REUSSIR_ENABLE_OPENXLA
void registerStablehloDialectsAndPasses(mlir::DialectRegistry &registry);
void registerIfrtDialectsAndPasses(mlir::DialectRegistry &registry);
#endif

int main(int argc, char **argv) {
  mlir::DialectRegistry registry;
#ifdef REUSSIR_ENABLE_OPENXLA
  registerStablehloDialectsAndPasses(registry);
  registerIfrtDialectsAndPasses(registry);
#endif
  mlir::registerAllDialects(registry);
  registry.insert<reussir::ReussirDialect>();
  registry.insert<mlir::sync::SyncDialect>();
  reussir::registerReussirBasicOpsLoweringInterface(registry);
  mlir::sync::registerConvertSyncToLLVMInterface(registry);
#ifdef REUSSIR_ENABLE_RCGMP
  registry.insert<mlir::rcgmp::RCGMPDialect>();
  reussir::registerRCGMPExternalModels(registry);
  mlir::registerPass([]() -> std::unique_ptr<mlir::Pass> {
    return mlir::rcgmp::createConvertRCGMPToSCFPass();
  });
#endif
  mlir::registerConvertToLLVMDependentDialectLoading(registry);
  mlir::registerAllExtensions(registry);
  mlir::arith::registerValueBoundsOpInterfaceExternalModels(registry);
  mlir::registerAllPasses();
  mlir::registerPass([]() -> std::unique_ptr<mlir::Pass> {
    return mlir::sync::createConvertSyncToSTDPass();
  });
  mlir::registerPass([]() -> std::unique_ptr<mlir::Pass> {
    return mlir::sync::createConvertSyncToLLVMPass();
  });
  mlir::registerPass([]() -> std::unique_ptr<mlir::Pass> {
    return reussir::createReussirBasicOpsLoweringPass();
  });
  mlir::registerPass([]() -> std::unique_ptr<mlir::Pass> {
    return reussir::createReussirIFRTJustInTimeTransformPass();
  });
  mlir::registerPass([]() -> std::unique_ptr<mlir::Pass> {
    return reussir::createReussirPreparePjrtPass();
  });
  mlir::registerPass([]() -> std::unique_ptr<mlir::Pass> {
    return reussir::createReussirConvertToSTDPass();
  });
  mlir::registerPass([]() -> std::unique_ptr<mlir::Pass> {
    return reussir::createReussirConvertToLLVMPass();
  });
  mlir::registerPass([]() -> std::unique_ptr<mlir::Pass> {
    return reussir::createReussirDebugInfoConversionPass();
  });
  mlir::registerPass([]() -> std::unique_ptr<mlir::Pass> {
    return reussir::createReussirClosureBetaReductionPass();
  });
  mlir::registerPass([]() -> std::unique_ptr<mlir::Pass> {
    return reussir::createReussirDefaultInlinerPass();
  });
  mlir::registerPass([]() -> std::unique_ptr<mlir::Pass> {
    return reussir::createReussirRcCreateSinkPass();
  });
  mlir::registerPass([]() -> std::unique_ptr<mlir::Pass> {
    return reussir::createReussirRcCreateFusionPass();
  });
  mlir::registerPass([]() -> std::unique_ptr<mlir::Pass> {
    return reussir::createReussirRcDispatchFusionPass();
  });
  mlir::registerPass([]() -> std::unique_ptr<mlir::Pass> {
    return reussir::createReussirEarlyPartialMovePass();
  });
  mlir::registerPass([]() -> std::unique_ptr<mlir::Pass> {
    return reussir::createReussirPartialMovePass();
  });
  mlir::registerPass([]() -> std::unique_ptr<mlir::Pass> {
    return reussir::createReussirRegionPatternsPass();
  });
  mlir::registerPass([]() -> std::unique_ptr<mlir::Pass> {
    return reussir::createReussirAcquireDropExpansionPass();
  });
  mlir::registerPass([]() -> std::unique_ptr<mlir::Pass> {
    return reussir::createReussirRcDecrementExpansionPass();
  });
  mlir::registerPass([]() -> std::unique_ptr<mlir::Pass> {
    return reussir::createReussirInferVariantTagPass();
  });
  mlir::registerPass([]() -> std::unique_ptr<mlir::Pass> {
    return reussir::createReussirIncDecCancellationPass();
  });
  mlir::registerPass([]() -> std::unique_ptr<mlir::Pass> {
    return reussir::createReussirPjrtDonationPass();
  });
  mlir::registerPass([]() -> std::unique_ptr<mlir::Pass> {
    return reussir::createReussirTokenInstantiationPass();
  });
  mlir::registerPass([]() -> std::unique_ptr<mlir::Pass> {
    return reussir::createReussirCompilePolymorphicFFIPass();
  });
  mlir::registerPass([]() -> std::unique_ptr<mlir::Pass> {
    return reussir::createReussirInstrumentNonlinearFFIPass();
  });
  mlir::registerPass([]() -> std::unique_ptr<mlir::Pass> {
    return reussir::createReussirClosureOutliningPass();
  });
  mlir::registerPass([]() -> std::unique_ptr<mlir::Pass> {
    return reussir::createReussirTokenReusePass();
  });
  mlir::registerPass([]() -> std::unique_ptr<mlir::Pass> {
    return reussir::createReussirSCCPPass();
  });
  mlir::registerPass([]() -> std::unique_ptr<mlir::Pass> {
    return reussir::createReussirDefaultInlinerPass();
  });
  mlir::registerPass([]() -> std::unique_ptr<mlir::Pass> {
    return reussir::createReussirSpecialPointerTagPass();
  });
  mlir::registerPass([]() -> std::unique_ptr<mlir::Pass> {
    return reussir::createReussirConvertVectorToLLVMPass();
  });
  mlir::registerPass([]() -> std::unique_ptr<mlir::Pass> {
    return reussir::createReussirAttachNativeTargetPass();
  });
  mlir::registerPass([]() -> std::unique_ptr<mlir::Pass> {
    return reussir::createReussirFixVectorScalePass();
  });
  mlir::registerPass([]() -> std::unique_ptr<mlir::Pass> {
    return reussir::createReussirLegalizeVectorStoragePass();
  });
  mlir::registerPass([]() -> std::unique_ptr<mlir::Pass> {
    return reussir::createReussirInvariantGroupAnalysisPass();
  });
  mlir::registerPass([]() -> std::unique_ptr<mlir::Pass> {
    return reussir::createReussirUniqueCarryingRecursionAnalysisPass();
  });
  mlir::registerPass([]() -> std::unique_ptr<mlir::Pass> {
    return reussir::createReussirTRMCRecursionAnalysisPass();
  });
  mlir::registerPass([]() -> std::unique_ptr<mlir::Pass> {
    return reussir::createReussirBorrowAnalysisRemarkPass();
  });
  mlir::registerPass([]() -> std::unique_ptr<mlir::Pass> {
    return reussir::createReussirBorrowSpecializationPass();
  });
  mlir::registerPass([]() -> std::unique_ptr<mlir::Pass> {
    return reussir::createReussirInstrumentCoveragePass();
  });
  mlir::registerPass([]() -> std::unique_ptr<mlir::Pass> {
    return reussir::createReussirEmitCoverageMappingPass();
  });
  mlir::registerPass([]() -> std::unique_ptr<mlir::Pass> {
    return reussir::createReussirEmitCoverageUnusedNamesPass();
  });
  return failed(mlir::MlirOptMain(
      argc, argv, "Reussir analysis and optimization driver\n", registry));
}
