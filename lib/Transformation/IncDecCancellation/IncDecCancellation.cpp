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
/// This file implements the Reussir increment/decrement cancellation pass.
///
//===----------------------------------------------------------------------===//

#include "Reussir/Transformation/IncDecCancellation.h"
#include "Reussir/Analysis/EquivalenceAnalysis.h"
#include "Reussir/Analysis/RcLowerBoundAnalysis.h"
#include "Reussir/Conversion/RcDecrementExpansion.h"
#include "Reussir/IR/ReussirDialect.h"
#include "Reussir/IR/ReussirOps.h"
#include "Reussir/IR/ReussirTypes.h"

#include <mlir/Dialect/Arith/IR/Arith.h>
#include <mlir/Dialect/SCF/IR/SCF.h>
#include <mlir/IR/Dominance.h>
#include <mlir/IR/Value.h>
#include <mlir/IR/Visitors.h>
#include <mlir/Interfaces/CallInterfaces.h>
#include <mlir/Interfaces/ControlFlowInterfaces.h>
#include <mlir/Interfaces/SideEffectInterfaces.h>
#include <mlir/Pass/Pass.h>
#include <optional>

namespace reussir {

#define GEN_PASS_DEF_REUSSIRINCDECCANCELLATIONPASS
#include "Reussir/Transformation/Passes.h.inc"

//===----------------------------------------------------------------------===//
// IncDecCancellationPass
//===----------------------------------------------------------------------===//

namespace {
struct IncDecCancellationPass
    : public impl::ReussirIncDecCancellationPassBase<IncDecCancellationPass> {
  using Base::Base;
  void runOnOperation() override {
    if (failed(runIncDecCancellation(getOperation())))
      signalPassFailure();
  }
};

ReussirRcDecOp findPostDominantAliasedRcDec(
    mlir::TypedValue<RcType> rcPtr, mlir::AliasAnalysis &aliasAnalysis,
    mlir::PostDominanceInfo &postDominanceInfo, mlir::Region &dropRegion) {
  ReussirRcDecOp fusionTarget{};
  dropRegion.walk([&](ReussirRcDecOp decOp) {
    if (isUnsafeRcOperation(decOp))
      return mlir::WalkResult::advance();
    auto aliasResult = aliasAnalysis.alias(decOp.getRcPtr(), rcPtr);
    if (postDominanceInfo.postDominates(decOp->getBlock(),
                                        &dropRegion.front()) &&
        aliasResult == mlir::AliasResult::MustAlias) {
      fusionTarget = decOp;
      return mlir::WalkResult::interrupt();
    }
    return mlir::WalkResult::advance();
  });
  return fusionTarget;
}

void eraseOrReplaceDecOp(ReussirRcDecOp decOp) {
  // A destructuring release does more than drop the box's count: it also
  // transfers a retain to each bound member (`reussir-rc-dispatch-fusion`
  // folded the member's own `rc.inc` into the release). Cancelling keeps
  // the box alive, but the members still owe their references — reissue
  // them at the release's position before it disappears.
  if (decOp.isDestructuring()) {
    mlir::OpBuilder builder(decOp);
    decOp.rematerializeBoundRetains(builder);
  }
  if (decOp.use_empty())
    decOp.erase();
  else {
    mlir::OpBuilder builder(decOp);
    auto replacement = ReussirNullableCreateOp::create(
        builder, decOp.getLoc(), decOp.getResultTypes(), nullptr);
    decOp.replaceAllUsesWith(replacement->getResults());
    decOp.erase();
  }
}

// Whether the scan from `inc` can go past `release`, the `rc.fetch_sub` of
// an expanded decrement. After the release, a different thread can free the
// box and each member that only the box kept alive. The retain can thus go
// past the release only when the count of its object stays positive without
// it: the bound counts this retain, so it must be two or more. The scan from
// the retain of an integer always stops at the release.
bool retainCanPassRelease(ReussirRcIncOp inc, ReussirRcFetchSubOp release,
                          std::optional<RcLowerBoundAnalysis> &bounds,
                          mlir::AliasAnalysis &aliasAnalysis) {
  if (!bounds)
    bounds.emplace(inc->getParentOfType<mlir::func::FuncOp>());
  if (bounds->boundAfter(release, inc.getRcPtr(), aliasAnalysis) < 2)
    return false;
  bounds->retainMovedAfter(release, inc.getRcPtr());
  return true;
}

// Moves `op` to the end of the else region of `branch`.
void moveToElseRegion(mlir::Operation *op, mlir::scf::IfOp branch) {
  if (branch.getElseRegion().empty()) {
    mlir::OpBuilder builder(branch);
    builder.createBlock(&branch.getElseRegion());
    mlir::scf::YieldOp::create(builder, branch.getLoc());
  }
  op->moveBefore(branch.elseYield());
}

// Whether `branch` tests the result of an `rc.fetch_sub` that the compiler
// made: it is the expanded decrement of an atomic box.
bool isAtomicExpandedDecrement(mlir::scf::IfOp branch) {
  if (!branch->hasAttr(kExpandedDecrementAttr))
    return false;
  mlir::Value condition = branch.getCondition();
  if (auto expect = condition.getDefiningOp<ReussirExpectOp>())
    condition = expect.getCondition();
  auto compare = condition.getDefiningOp<mlir::arith::CmpIOp>();
  auto release =
      compare ? compare.getLhs().getDefiningOp<ReussirRcFetchSubOp>() : nullptr;
  return release && !release.getUnsafe();
}

// A retain that follows the expanded decrement of an atomic box cancels the
// release of the same object in the then region: the retain moves into the
// else region. On the else path the retain only runs earlier. On the then
// path the function takes the reference of the box. The scan stops at an op
// that reads a count, because the retain would change the count it reads.
void cancelRetainsAfterAtomicRelease(
    mlir::func::FuncOp func, mlir::AliasAnalysis &aliasAnalysis,
    mlir::PostDominanceInfo &postDominanceInfo) {
  llvm::SmallVector<mlir::scf::IfOp> branches;
  func->walk([&](mlir::scf::IfOp branch) {
    if (isAtomicExpandedDecrement(branch))
      branches.push_back(branch);
  });
  if (branches.empty())
    return;
  mlir::DominanceInfo dominanceInfo(func);
  for (mlir::scf::IfOp branch : branches) {
    mlir::Operation *next = branch->getNextNode();
    while (next && (leavesCountsAlone(next) || isUnsafeRcRetain(next)) &&
           !llvm::isa<ReussirRcFetchOp, ReussirRcIsUniqueOp>(next)) {
      auto inc = llvm::dyn_cast<ReussirRcIncOp>(next);
      next = next->getNextNode();
      if (!inc || !inc.isSingleAcquire() ||
          !dominanceInfo.properlyDominates(inc.getRcPtr(), branch))
        continue;
      ReussirRcDecOp dec = findPostDominantAliasedRcDec(
          inc.getRcPtr(), aliasAnalysis, postDominanceInfo,
          branch.getThenRegion());
      if (!dec)
        continue;
      moveToElseRegion(inc, branch);
      eraseOrReplaceDecOp(dec);
    }
  }
}

// Cancel a retain on paths that immediately release it, keeping the retain
// at the entry of the other path. In particular, a borrowed lookup need only
// retain its result when the key matches, not on every node it visits.
bool cancelIntoIf(ReussirRcIncOp inc, mlir::scf::IfOp branch,
                  mlir::AliasAnalysis &aliasAnalysis) {
  if (branch.getElseRegion().empty())
    return false;
  auto leadingRelease = [&](mlir::Region &region) {
    auto dec = llvm::dyn_cast<ReussirRcDecOp>(region.front().front());
    return dec && !isUnsafeRcOperation(dec) && !dec.isDestructuring() &&
                   aliasAnalysis.alias(dec.getRcPtr(), inc.getRcPtr()) ==
                       mlir::AliasResult::MustAlias
               ? dec
               : ReussirRcDecOp{};
  };
  auto thenDec = leadingRelease(branch.getThenRegion());
  auto elseDec = leadingRelease(branch.getElseRegion());
  if (!thenDec && !elseDec)
    return false;
  if (thenDec)
    eraseOrReplaceDecOp(thenDec);
  if (elseDec)
    eraseOrReplaceDecOp(elseDec);
  if (thenDec && elseDec)
    inc.erase();
  else {
    mlir::Block &kept = thenDec ? branch.getElseRegion().front()
                                : branch.getThenRegion().front();
    inc->moveBefore(&kept, kept.begin());
  }
  return true;
}

// Whether `op` is a structured branch whose regions execute at most once
// with exactly one region taken, and whose results are all trivial (their
// validity cannot depend on the released box). Loops are excluded, as is an
// `scf.if` without an else (its implicit empty path never releases).
bool isSingleShotTrivialBranch(mlir::Operation *op) {
  if (llvm::isa<mlir::LoopLikeOpInterface>(op))
    return false;
  if (auto ifOp = llvm::dyn_cast<mlir::scf::IfOp>(op)) {
    if (ifOp.getElseRegion().empty())
      return false;
  } else if (!llvm::isa<mlir::scf::IndexSwitchOp, ReussirRecordDispatchOp,
                        ReussirNullableDispatchOp>(op)) {
    return false;
  }
  return llvm::all_of(op->getResultTypes(), [](mlir::Type type) {
    return isTriviallyCopyable(type);
  });
}

// Collects the release of `rcPtr` on *every* path through `region`: either a
// direct release at the region's top level, or a nested single-shot branch
// all of whose paths release. Everything before the release must leave the
// box's count alone (borrows are fine; anything else touching the pointer,
// or an opaque op, disqualifies the path).
bool armReleasesOnAllPaths(mlir::Region &region, mlir::TypedValue<RcType> rcPtr,
                           mlir::AliasAnalysis &aliasAnalysis,
                           llvm::SmallVectorImpl<ReussirRcDecOp> &releases) {
  if (!region.hasOneBlock())
    return false;
  for (mlir::Operation &op : region.front()) {
    if (isUnsafeRcRelease(&op))
      return false;
    if (auto dec = llvm::dyn_cast<ReussirRcDecOp>(op)) {
      if (aliasAnalysis.alias(dec.getRcPtr(), rcPtr) ==
          mlir::AliasResult::MustAlias) {
        releases.push_back(dec);
        return true;
      }
      if (aliasAnalysis.alias(dec.getRcPtr(), rcPtr) !=
          mlir::AliasResult::NoAlias)
        return false;
      continue;
    }
    if (isSingleShotTrivialBranch(&op)) {
      llvm::SmallVector<ReussirRcDecOp> nested;
      bool all = op.getNumRegions() > 0;
      for (mlir::Region &inner : op.getRegions())
        if (!armReleasesOnAllPaths(inner, rcPtr, aliasAnalysis, nested)) {
          all = false;
          break;
        }
      if (all) {
        releases.append(nested.begin(), nested.end());
        return true;
      }
      return false;
    }
    if (llvm::is_contained(op.getOperands(), mlir::Value(rcPtr)) &&
        !llvm::isa<ReussirRcBorrowOp>(op))
      return false;
    if (op.getNumRegions() > 0 || llvm::isa<mlir::CallOpInterface>(op))
      return false;
  }
  return false;
}

// `inc %v` followed by a dispatch over `%v` whose *every* arm releases the
// box is borrow semantics in disguise: the increment and the arm releases
// cancel. A destructuring release (see `reussir-rc-dispatch-fusion`)
// additionally fused away the arm's bound-member retains — on the now
// certainly-shared path the arm still needs its own references, so they are
// rematerialized at the release's position. This is what reduces an inlined
// read-only predicate (rbtree's `is_red`) to pure tag loads.
bool cancelIntoDispatch(ReussirRcIncOp incOp, ReussirRecordDispatchOp dispatch,
                        mlir::AliasAnalysis &aliasAnalysis) {
  auto borrow = llvm::dyn_cast_if_present<ReussirRcBorrowOp>(
      dispatch.getVariant().getDefiningOp());
  if (!borrow || aliasAnalysis.alias(borrow.getRcPtr(), incOp.getRcPtr()) !=
                     mlir::AliasResult::MustAlias)
    return false;

  llvm::SmallVector<ReussirRcDecOp> releases;
  for (mlir::Region &region : dispatch.getRegions())
    if (!armReleasesOnAllPaths(region, incOp.getRcPtr(), aliasAnalysis,
                               releases))
      return false;

  for (ReussirRcDecOp dec : releases)
    eraseOrReplaceDecOp(dec);
  incOp.erase();
  return true;
}

// The release of `word` (a counted word, e.g. an integer member) on every
// path through `dropRegion`, if any.
mlir::Operation *findPostDominantAliasedRelease(
    mlir::Value word, mlir::AliasAnalysis &aliasAnalysis,
    mlir::PostDominanceInfo &postDominanceInfo, mlir::Region &dropRegion) {
  mlir::Operation *fusionTarget = nullptr;
  dropRegion.walk([&](mlir::Operation *op) {
    mlir::Value released = getRCGMPReleasedValue(op);
    if (released &&
        postDominanceInfo.postDominates(op->getBlock(), &dropRegion.front()) &&
        aliasAnalysis.alias(released, word) == mlir::AliasResult::MustAlias) {
      fusionTarget = op;
      return mlir::WalkResult::interrupt();
    }
    return mlir::WalkResult::advance();
  });
  return fusionTarget;
}

// A counted word's retain cancels with a release of the same word under the
// rules `rc.inc` follows: a release in the unique branch of an expanded
// decrement moves the retain into the shared branch, and a directly
// following release cancels it outright. The scan to that release also
// passes `reussir.ref.spilled`, which only fills a fresh stack slot: the
// expanded drop of a by-value record reads the members back through the
// record's spill, so a member retained on its extract meets its release
// there, as an rc member does.
void cancelCountedWordRetains(mlir::func::FuncOp func,
                              mlir::AliasAnalysis &aliasAnalysis,
                              mlir::PostDominanceInfo &postDominanceInfo) {
  llvm::SmallVector<mlir::Operation *> retains;
  func->walk([&](mlir::Operation *op) {
    if (getRCGMPRetainedValue(op))
      retains.push_back(op);
  });
  for (mlir::Operation *retain : retains) {
    mlir::Value word = getRCGMPRetainedValue(retain);
    for (mlir::Operation *next = retain->getNextNode(); next;
         next = next->getNextNode()) {
      if (isUnsafeRcRelease(next))
        break;
      if (auto ifOp = llvm::dyn_cast<mlir::scf::IfOp>(next)) {
        if (!ifOp->hasAttr(kExpandedDecrementAttr))
          break;
        mlir::Operation *release = findPostDominantAliasedRelease(
            word, aliasAnalysis, postDominanceInfo, ifOp.getThenRegion());
        if (release) {
          moveToElseRegion(retain, ifOp);
          release->erase();
        }
        break;
      }
      if (mlir::Value released = getRCGMPReleasedValue(next)) {
        if (aliasAnalysis.alias(released, word) ==
            mlir::AliasResult::MustAlias) {
          next->erase();
          retain->erase();
        }
        break;
      }
      if (!leavesCountsAlone(next) && !isUnsafeRcRetain(next) &&
          !llvm::isa<ReussirRefSpilledOp>(next))
        break;
    }
  }
}

} // namespace

llvm::LogicalResult runIncDecCancellation(mlir::func::FuncOp func) {
  mlir::AliasAnalysis aliasAnalysis(func);
  registerAliasAnalysisImplementations(aliasAnalysis);
  mlir::PostDominanceInfo postDominanceInfo(func);
  std::optional<RcLowerBoundAnalysis> bounds;
  llvm::SmallVector<ReussirRcIncOp> incOps;
  func->walk([&](ReussirRcIncOp op) { incOps.push_back(op); });
  for (auto op : incOps) {
    if (isUnsafeRcOperation(op) || !op.isSingleAcquire())
      continue;
    // iterate all succeeding operations in the same block
    mlir::Operation *next = op->getNextNode();
    while (next) {
      // A manual retain releases nothing: the scan goes past it. A manual
      // release stops the scan as each release does.
      if (isUnsafeRcRelease(next))
        break;
      if (auto release = llvm::dyn_cast<ReussirRcFetchSubOp>(next);
          release && !retainCanPassRelease(op, release, bounds, aliasAnalysis))
        break;
      if (auto ifOp = llvm::dyn_cast<mlir::scf::IfOp>(next)) {
        // This is a similar situation as other aborting cases.
        if (!ifOp->hasAttr(kExpandedDecrementAttr)) {
          cancelIntoIf(op, ifOp, aliasAnalysis);
          break;
        }
        ReussirRcDecOp decOp = findPostDominantAliasedRcDec(
            op.getRcPtr(), aliasAnalysis, postDominanceInfo,
            ifOp.getThenRegion());
        if (decOp) {
          moveToElseRegion(op, ifOp);
          eraseOrReplaceDecOp(decOp);
          break;
        }
      }

      if (auto decOp = llvm::dyn_cast<ReussirRcDecOp>(next)) {
        if (aliasAnalysis.alias(op.getRcPtr(), decOp.getRcPtr()) ==
            mlir::AliasResult::MustAlias) {
          op.erase();
          eraseOrReplaceDecOp(decOp);
        }
        // avoid nested decrement operation that may mess up the cancellation
        // maybe this should be handled more gracefully to continue the
        // cancellation if the decrement is known to be disjoint from the
        // increment.
        break;
      }
      // A call *site* (`mlir::CallOpInterface`, e.g. `func.call`) is opaque: it
      // may consume the incremented value (a closure application lowers to a
      // `func.call` that takes ownership of its closure), so cancelling across
      // it could drop a live reference. Guard on the call-site interface —
      // *not* `CallableOpInterface`, which is the call *target* (`func.func`)
      // and never appears mid-block. A control-flow op with regions is likewise
      // opaque.
      if (llvm::isa<mlir::CallOpInterface>(next))
        break;
      if (auto dispatch = llvm::dyn_cast<ReussirRecordDispatchOp>(next)) {
        cancelIntoDispatch(op, dispatch, aliasAnalysis);
        break;
      }
      if (llvm::isa<mlir::RegionBranchOpInterface>(next))
        break;
      // `reussir.ref.drop` releases every rc reachable *through* the referenced
      // value (the first cancellation run precedes acquire/drop expansion, so
      // it appears here unexpanded). The incremented rc may be stored inside
      // the dropped value — e.g. a spilled `[value]` enum whose payload was
      // just loaded — and since the reference operand never aliases the rc
      // pointer itself, no operand alias query can prove disjointness.
      // Cancelling across it lets the drop take the count to zero while the
      // payload is still live. A drop of a trivially-copyable element expands
      // to nothing and stays transparent. `reussir.region.cleanup` likewise
      // releases the region's objects wholesale.
      if (auto dropOp = llvm::dyn_cast<ReussirRefDropOp>(next);
          dropOp &&
          !isTriviallyCopyable(dropOp.getRef().getType().getElementType()))
        break;
      if (llvm::isa<ReussirRegionCleanupOp>(next))
        break;
      // `reussir.cell.set` implicitly releases the old cell element. Like
      // `ref.drop`, the released rc is reachable only *through* the cell, so
      // no operand alias query can prove it disjoint from the incremented
      // pointer; cancelling across it could let the release hit zero while
      // the value is still live. A set of a trivially-copyable element
      // expands to a plain store and stays transparent.
      if (auto setOp = llvm::dyn_cast<ReussirCellSetOp>(next);
          setOp &&
          !isTriviallyCopyable(setOp.getCell().getType().getElementType()))
        break;
      // A `reussir.cell.rmw` or `reussir.cell.rdlock` body is arbitrary
      // nested code (it may drop the moved-out or cloned element or anything
      // else) that this same-block scan never visits — treat the whole op as
      // opaque.
      if (llvm::isa<ReussirCellRmwOp, ReussirCellRdlockOp>(next))
        break;
      // Count-*observing* ops: `array.with_unique_view`, `closure.uniqify`
      // and a standalone `rc.is_unique` read `count == 1` to decide between
      // in-place mutation and a defensive clone. The inc/dec pair around them
      // is not redundant — it is exactly what makes the count observation see
      // the value as shared — so cancelling across them would turn a
      // copy-on-write into an in-place mutation of a live shared value.
      if (auto viewOp = llvm::dyn_cast<ReussirArrayWithUniqueViewOp>(next);
          viewOp && aliasAnalysis.alias(op.getRcPtr(), viewOp.getArray()) !=
                        mlir::AliasResult::NoAlias)
        break;
      if (auto uniqifyOp = llvm::dyn_cast<ReussirClosureUniqifyOp>(next);
          uniqifyOp &&
          aliasAnalysis.alias(op.getRcPtr(), uniqifyOp.getClosure()) !=
              mlir::AliasResult::NoAlias)
        break;
      if (auto isUniqueOp = llvm::dyn_cast<ReussirRcIsUniqueOp>(next);
          isUniqueOp &&
          aliasAnalysis.alias(op.getRcPtr(), isUniqueOp.getRcPtr()) !=
              mlir::AliasResult::NoAlias)
        break;
      // `closure.apply`/`closure.eval` consume/mutate only their own closure
      // operand, so they are risky only when that operand may alias the
      // incremented pointer; an application of an unrelated closure is harmless
      // and does not block the cancellation.
      if (auto applyOp = llvm::dyn_cast<ReussirClosureApplyOp>(next);
          applyOp && aliasAnalysis.alias(op.getRcPtr(), applyOp.getClosure()) !=
                         mlir::AliasResult::NoAlias)
        break;
      if (auto evalOp = llvm::dyn_cast<ReussirClosureEvalOp>(next);
          evalOp && aliasAnalysis.alias(op.getRcPtr(), evalOp.getClosure()) !=
                        mlir::AliasResult::NoAlias)
        break;
      next = next->getNextNode();
    }
  }
  cancelRetainsAfterAtomicRelease(func, aliasAnalysis, postDominanceInfo);
  cancelCountedWordRetains(func, aliasAnalysis, postDominanceInfo);
  return mlir::success();
}

} // namespace reussir
