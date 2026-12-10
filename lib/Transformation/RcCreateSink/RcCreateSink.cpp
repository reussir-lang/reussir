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
/// This file implements sinking of Reussir rc.create operations.
///
//===----------------------------------------------------------------------===//

#include "Reussir/IR/ReussirDialect.h"
#include "Reussir/IR/ReussirOps.h"

#include <llvm/ADT/TypeSwitch.h>
#include <mlir/Dialect/Func/IR/FuncOps.h>
#include <mlir/Dialect/SCF/IR/SCF.h>
#include <mlir/IR/PatternMatch.h>
#include <mlir/Pass/Pass.h>
#include <mlir/Transforms/GreedyPatternRewriteDriver.h>

namespace reussir {

#define GEN_PASS_DEF_REUSSIRRCCREATESINKPASS
#include "Reussir/Transformation/Passes.h.inc"

namespace {

bool isAtomicBox(mlir::Value rcPtr) {
  return llvm::cast<RcType>(rcPtr.getType()).getAtomicKind() ==
         AtomicKind::atomic;
}

// The unique path of a plain decrement keeps the count at 1, so a create
// that reuses its storage can skip the count store. An atomic decrement
// (`rc.fetch_sub`) sets the count to 0. This function finds if `token` can
// come from the storage of an atomic box.
bool mayReuseAtomicBox(mlir::Value token) {
  mlir::Operation *def = token.getDefiningOp();
  if (!def)
    return false;
  return llvm::TypeSwitch<mlir::Operation *, bool>(def)
      .Case(
          [](ReussirRcReinterpretOp op) { return isAtomicBox(op.getRcPtr()); })
      .Case([](ReussirRcDecOp op) { return isAtomicBox(op.getRcPtr()); })
      .Case([](ReussirTokenLaunderOp op) {
        return mayReuseAtomicBox(op.getToken());
      })
      .Case([](ReussirNullableCoerceOp op) {
        return mayReuseAtomicBox(op.getNullable());
      })
      .Case([](ReussirNullableCreateOp op) {
        return op.getPtr() && mayReuseAtomicBox(op.getPtr());
      })
      .Case([&](mlir::scf::IfOp op) {
        unsigned index = llvm::cast<mlir::OpResult>(token).getResultNumber();
        return llvm::any_of(op->getRegions(), [&](mlir::Region &region) {
          return !region.empty() &&
                 mayReuseAtomicBox(
                     region.front().getTerminator()->getOperand(index));
        });
      })
      .Default(false);
}

template <typename CreateOp>
struct SinkRcCreateIntoExpandedEnsurePattern
    : public mlir::OpRewritePattern<CreateOp> {
  using mlir::OpRewritePattern<CreateOp>::OpRewritePattern;

  static bool isMatchCandidate(CreateOp create, mlir::scf::IfOp ifOp) {
    if (!create.getToken() || !ifOp ||
        !ifOp->hasAttr(REUSSIR_EXPANDED_ENSURE_ATTR))
      return false;
    if (ifOp.getNumResults() != 1 || !ifOp->hasOneUse())
      return false;
    if (create.getToken() != ifOp.getResult(0))
      return false;
    if (ifOp->getBlock() != create->getBlock())
      return false;
    if (ifOp->getNextNode() != create.getOperation())
      return false;
    return true;
  }

  static CreateOp cloneCreateIntoBranch(mlir::PatternRewriter &rewriter,
                                        CreateOp create,
                                        mlir::Value branchToken,
                                        mlir::scf::YieldOp yieldOp,
                                        bool skipRc) {
    rewriter.setInsertionPoint(yieldOp);
    auto *clonedOp = rewriter.clone(*create.getOperation());
    auto clonedCreate = llvm::cast<CreateOp>(clonedOp);
    clonedCreate.getTokenMutable().assign(branchToken);
    if (skipRc)
      clonedCreate.setSkipRcAttr(rewriter.getUnitAttr());
    return clonedCreate;
  }

  static void rewriteRegionYield(mlir::PatternRewriter &rewriter,
                                 CreateOp create, mlir::Block &block,
                                 bool skipRc) {
    auto yieldOp = llvm::cast<mlir::scf::YieldOp>(block.getTerminator());
    auto sunkCreate = cloneCreateIntoBranch(
        rewriter, create, yieldOp.getOperand(0), yieldOp, skipRc);
    rewriter.replaceOpWithNewOp<mlir::scf::YieldOp>(yieldOp,
                                                    sunkCreate.getRcPtr());
  }

  mlir::LogicalResult
  matchAndRewrite(CreateOp create,
                  mlir::PatternRewriter &rewriter) const override {
    auto ifOp = llvm::dyn_cast_or_null<mlir::scf::IfOp>(
        create.getToken().getDefiningOp());
    if (!isMatchCandidate(create, ifOp))
      return mlir::failure();
    bool skipRc = !mayReuseAtomicBox(ifOp.thenYield().getOperand(0));

    auto newIf = mlir::scf::IfOp::create(
        rewriter, ifOp.getLoc(), create.getRcPtr().getType(),
        ifOp.getCondition(),
        /*addThenRegion=*/true, /*addElseRegion=*/true);
    newIf->setAttrs(ifOp->getAttrs());
    newIf->removeAttr(REUSSIR_EXPANDED_ENSURE_ATTR);

    rewriter.inlineBlockBefore(&ifOp.getThenRegion().front(),
                               &newIf.getThenRegion().front(),
                               newIf.getThenRegion().front().begin());
    rewriter.inlineBlockBefore(&ifOp.getElseRegion().front(),
                               &newIf.getElseRegion().front(),
                               newIf.getElseRegion().front().begin());

    rewriteRegionYield(rewriter, create, newIf.getThenRegion().front(), skipRc);
    rewriteRegionYield(rewriter, create, newIf.getElseRegion().front(),
                       /*skipRc=*/false);

    rewriter.replaceOp(create, newIf.getResults());
    rewriter.eraseOp(ifOp);
    return mlir::success();
  }
};

struct RcCreateSinkPass
    : public impl::ReussirRcCreateSinkPassBase<RcCreateSinkPass> {
  using Base::Base;

  void runOnOperation() override {
    mlir::RewritePatternSet patterns(&getContext());
    patterns
        .add<SinkRcCreateIntoExpandedEnsurePattern<ReussirRcCreateOp>,
             SinkRcCreateIntoExpandedEnsurePattern<ReussirArrayInstantiateOp>>(
            &getContext());
    if (mlir::failed(
            mlir::applyPatternsGreedily(getOperation(), std::move(patterns))))
      signalPassFailure();
  }
};

} // namespace
} // namespace reussir
