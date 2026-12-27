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
/// `reussir-borrow-specialization`, which acts on `BorrowAnalysis`.
///
/// A call whose argument is live-through at a borrowable position is switched
/// to a private clone of the callee that takes the argument borrowed. The
/// owned original stays for every other call. The caller's retain feeding the
/// call goes away; the clone neither retains nor releases the parameter. The
/// pass follows the analysis's call sites; a call in a clone is classified as
/// the call it copies.
///
/// In a clone, the borrowed parameters are pinned: their caller keeps them
/// alive for the whole call. So is every counted value loaded through them
/// from immutable storage; a write to a cell releases the value that was read
/// from it. A pinned value that the body only releases or passes at borrowable
/// positions needs no reference: its retains and releases are erased, and
/// those calls are switched too (a pinned argument always outlives the call).
/// A loan that is stored, returned or passed owned keeps the owned body's
/// retain and its calls stay owned. The parameters themselves never escape
/// (`BorrowAnalysis`). Allocation-free recursive traversals also borrow at
/// last-use entry calls when the root is shared. An entry wrapper keeps it
/// alive and releases it afterward. Unique roots keep the owned traversal,
/// which frees nodes as it visits them.
///
/// Clones are made on demand, one per callee and set of borrowed positions,
/// and their bodies get the same treatment; this covers recursion, mutual
/// recursion and chains of borrowed calls.
///
//===----------------------------------------------------------------------===//

#include "Reussir/Analysis/BorrowAnalysis.h"
#include "Reussir/Analysis/EquivalenceAnalysis.h"
#include "Reussir/IR/ReussirDialect.h"
#include "Reussir/IR/ReussirOps.h"
#include "Reussir/IR/ReussirTypes.h"
#include "Reussir/Transformation/Passes.h"
#include "Reussir/Transformation/Specialization.h"

#include <llvm/ADT/DenseSet.h>
#include <llvm/ADT/StringMap.h>
#include <mlir/Dialect/Arith/IR/Arith.h>
#include <mlir/Dialect/SCF/IR/SCF.h>
#include <mlir/Interfaces/SideEffectInterfaces.h>

namespace reussir {

#define GEN_PASS_DEF_REUSSIRBORROWSPECIALIZATIONPASS
#include "Reussir/Transformation/Passes.h.inc"

namespace {
// Counted values loaded through `root`: a read-only `rc.borrow`, then
// projections and dispatch arms, then a load of immutable storage.
void collectLoans(mlir::Value root, llvm::SmallVectorImpl<mlir::Value> &out) {
  llvm::SmallVector<mlir::Value> refs;
  for (mlir::Operation *user : root.getUsers())
    if (auto borrow = llvm::dyn_cast<ReussirRcBorrowOp>(user);
        borrow && isReadOnlyBorrow(borrow))
      refs.push_back(borrow.getResult());
  for (size_t i = 0; i < refs.size(); ++i)
    for (mlir::Operation *user : refs[i].getUsers()) {
      if (auto project = llvm::dyn_cast<ReussirRefProjectOp>(user))
        refs.push_back(project.getResult());
      else if (llvm::isa<ReussirRecordDispatchOp>(user))
        for (mlir::Region &arm : user->getRegions())
          llvm::append_range(refs, arm.getArguments());
      else if (auto load = llvm::dyn_cast<ReussirRefLoadOp>(user);
               load && llvm::isa<RcType>(load.getType()) &&
               isImmutableRecordStorage(load.getRef()))
        out.push_back(load.getResult());
    }
}

// Restrict lifetime extension to traversals with no allocation/reuse benefit.
// Only self calls are allowed, so adding a release in an outside caller cannot
// turn a recursive tail call into an accumulating chain of cleanup frames.
llvm::BitVector getTraversalParameters(mlir::func::FuncOp function,
                                       const BorrowAnalysis &analysis) {
  llvm::BitVector positions = analysis.getBorrowable(function);
  if (positions.none())
    return positions;
  bool readsOnly = true;
  llvm::SmallVector<mlir::func::CallOp> recursiveCalls;
  function.walk([&](mlir::Operation *op) {
    if (op == function.getOperation())
      return;
    if (auto call = llvm::dyn_cast<mlir::func::CallOp>(op)) {
      if (call.getCallee() == function.getSymName())
        recursiveCalls.push_back(call);
      else
        readsOnly = false;
    } else if (auto dec = llvm::dyn_cast<ReussirRcDecOp>(op)) {
      readsOnly &= !dec.isDestructuring() && dec->use_empty();
    } else if (!llvm::isa<ReussirRecordDispatchOp>(op) &&
               !op->hasTrait<mlir::OpTrait::HasRecursiveMemoryEffects>() &&
               !leavesCountsAlone(op)) {
      readsOnly = false;
    }
  });
  if (!readsOnly || recursiveCalls.empty()) {
    positions.reset();
    return positions;
  }
  for (unsigned index : llvm::make_early_inc_range(positions.set_bits())) {
    llvm::SmallVector<mlir::Value> loans;
    collectLoans(function.getArgument(index), loans);
    for (size_t i = 0; i < loans.size(); ++i)
      collectLoans(loans[i], loans);
    if (llvm::none_of(recursiveCalls, [&](mlir::func::CallOp call) {
          return llvm::is_contained(loans, call.getOperand(index));
        }))
      positions.reset(index);
  }
  return positions;
}

class BorrowSpecializer {
public:
  explicit BorrowSpecializer(mlir::ModuleOp module)
      : module(module), symbols(module), analysis(module) {
    for (const BorrowAnalysis::CallSite &site : analysis.getCallSites())
      sites[site.call] = &site;
    for (auto function : module.getOps<mlir::func::FuncOp>())
      traversals[function] = getTraversalParameters(function, analysis);
  }

  mlir::LogicalResult run() {
    llvm::SmallVector<mlir::func::FuncOp> functions(
        module.getOps<mlir::func::FuncOp>());
    for (auto function : functions)
      if (!function.isExternal())
        rewriteCalls(function, {});
    while (!pending.empty()) {
      auto [clone, positions] = pending.pop_back_val();
      llvm::DenseSet<mlir::Value> pinned;
      if (mlir::failed(unpin(clone, positions, pinned)))
        return mlir::failure();
      rewriteCalls(clone, pinned);
    }
    return mlir::success();
  }

private:
  // A callee as the function it copies and the positions it borrows.
  struct Origin {
    mlir::func::FuncOp function;
    llvm::BitVector positions;
  };

  Origin resolve(mlir::func::CallOp call) {
    auto callee = symbols.lookup<mlir::func::FuncOp>(call.getCallee());
    if (auto it = origins.find(callee); it != origins.end())
      return it->second;
    return {callee, llvm::BitVector(callee ? callee.getNumArguments() : 0u)};
  }

  mlir::func::FuncOp getClone(mlir::func::FuncOp function,
                              const llvm::BitVector &positions) {
    std::string name = (function.getName() + ".borrowed").str();
    for (unsigned index : positions.set_bits())
      name += "_" + std::to_string(index);
    if (auto it = clones.find(name); it != clones.end())
      return it->second;
    mlir::IRMapping mapping;
    auto clone = clonePrivateSpecialization(function, name, symbols, &mapping);
    function.walk([&](mlir::func::CallOp call) {
      copies[mapping.lookup(call.getOperation())] = call;
    });
    for (unsigned index : positions.set_bits())
      clone.setArgAttr(index, BorrowedAttr::name,
                       BorrowedAttr::get(module.getContext()));
    clones[name] = clone;
    origins[clone] = {function, positions};
    pending.push_back({clone, positions});
    return clone;
  }

  // A unique root benefits from consuming nodes during the traversal. A
  // shared root instead pins the traversal and needs just one release.
  mlir::func::FuncOp getTraversalEntry(const Origin &target,
                                       const llvm::BitVector &lastUse) {
    auto function = target.function;
    const auto &positions = target.positions;
    auto borrowed = getClone(function, positions);
    std::string name = (borrowed.getName() + ".entry").str();
    for (unsigned index : lastUse.set_bits())
      name += "_" + std::to_string(index);
    if (auto it = entries.find(name); it != entries.end())
      return it->second;
    llvm::BitVector ownedPositions = positions;
    ownedPositions.reset(lastUse);
    auto owned =
        ownedPositions.any() ? getClone(function, ownedPositions) : function;
    auto entry = clonePrivateSpecialization(function, name, symbols);
    entry.getBody().getBlocks().clear();
    auto *block = entry.addEntryBlock();
    mlir::OpBuilder builder(block, block->begin());
    auto loc = withoutSubprogram(entry.getLoc());
    entry->setAttr("reussir.borrow_entry", builder.getUnitAttr());
    for (unsigned index : ownedPositions.set_bits())
      entry.setArgAttr(index, BorrowedAttr::name,
                       BorrowedAttr::get(module.getContext()));
    mlir::Value unique;
    for (unsigned index : lastUse.set_bits()) {
      mlir::Value test = ReussirRcIsUniqueOp::create(
          builder, loc, builder.getI1Type(), block->getArgument(index));
      unique = unique ? mlir::arith::OrIOp::create(builder, loc, unique, test)
                      : test;
    }
    auto branch = mlir::scf::IfOp::create(
        builder, loc, unique,
        [&](mlir::OpBuilder &body, mlir::Location loc) {
          auto call = mlir::func::CallOp::create(body, loc, owned,
                                                 block->getArguments());
          mlir::scf::YieldOp::create(body, loc, call.getResults());
        },
        [&](mlir::OpBuilder &body, mlir::Location loc) {
          auto call = mlir::func::CallOp::create(body, loc, borrowed,
                                                 block->getArguments());
          for (unsigned index : lastUse.set_bits())
            ReussirRcDecOp::create(
                body, loc, NullableType{}, block->getArgument(index),
                mlir::IntegerAttr{}, mlir::DenseI64ArrayAttr{});
          mlir::scf::YieldOp::create(body, loc, call.getResults());
        });
    mlir::func::ReturnOp::create(builder, loc, branch.getResults());
    entries[name] = entry;
    origins[entry] = {function, ownedPositions};
    return entry;
  }

  // A use that leaves a pinned value unconsumed once the calls are switched.
  bool isPinnedUse(mlir::OpOperand &use) {
    return isNonConsumingUse(use, [&](mlir::func::CallOp call, unsigned index) {
      Origin origin = resolve(call);
      return origin.function && analysis.isBorrowable(origin.function, index);
    });
  }

  // Erases the counts of the clone's pinned values that need none and
  // collects those values: the borrowed parameters, and the loans through
  // them that never escape.
  mlir::LogicalResult unpin(mlir::func::FuncOp clone,
                            const llvm::BitVector &positions,
                            llvm::DenseSet<mlir::Value> &pinned) {
    llvm::SmallVector<mlir::Value> candidates;
    for (unsigned index : positions.set_bits())
      candidates.push_back(clone.getArgument(index));
    for (size_t i = 0; i < candidates.size(); ++i)
      collectLoans(candidates[i], candidates);
    for (mlir::Value value : candidates)
      if (llvm::all_of(value.getUses(),
                       [&](mlir::OpOperand &use) { return isPinnedUse(use); }))
        pinned.insert(value);
    for (unsigned index : positions.set_bits())
      if (!pinned.contains(clone.getArgument(index)))
        return clone.emitError()
               << "borrowed parameter #" << index << " escapes its clone";
    for (mlir::Value value : pinned)
      for (mlir::Operation *user : llvm::make_early_inc_range(value.getUsers()))
        if (llvm::isa<ReussirRcIncOp, ReussirRcDecOp>(user))
          user->erase();
    return mlir::success();
  }

  // Switches the calls of `function` that can take arguments borrowed:
  // pinned ones, and live-through ones whose feeding retain is removed.
  void rewriteCalls(mlir::func::FuncOp function,
                    const llvm::DenseSet<mlir::Value> &pinned) {
    if (function->hasAttr("reussir.borrow_entry"))
      return;
    auto caller = function;
    if (auto it = origins.find(function); it != origins.end())
      caller = it->second.function;
    llvm::SmallVector<mlir::func::CallOp> calls;
    function.walk([&](mlir::func::CallOp call) { calls.push_back(call); });
    for (auto call : calls) {
      Origin origin = resolve(call);
      if (!origin.function)
        continue;
      llvm::BitVector positions = origin.positions;
      llvm::SmallVector<ReussirRcIncOp> retains;
      llvm::BitVector lastUse(positions.size());
      // A call in a clone is classified as the call it copies.
      mlir::func::CallOp original = copies.lookup(call);
      const BorrowAnalysis::CallSite *site =
          sites.lookup(original ? original : call);
      for (unsigned index :
           analysis.getBorrowable(origin.function).set_bits()) {
        mlir::Value arg = call.getOperand(index);
        if (positions.test(index))
          continue;
        if (pinned.contains(arg)) {
          positions.set(index);
          continue;
        }
        if (!site)
          continue;
        if (site->lastUse.test(index) && caller != origin.function &&
            traversals.lookup(origin.function).test(index) &&
            llvm::count(call.getOperands(), arg) == 1) {
          positions.set(index);
          lastUse.set(index);
        } else if (site->liveThrough.test(index)) {
          if (auto retain = findFeedingRetain(arg, call)) {
            positions.set(index);
            retains.push_back(retain);
          }
        }
      }
      if (positions == origin.positions)
        continue;
      // Clone before dropping the retains: the callee may be this very
      // function, and its clone must copy a body in which every call and
      // its retains still agree.
      mlir::func::FuncOp clone =
          lastUse.any()
              ? getTraversalEntry({origin.function, positions}, lastUse)
              : getClone(origin.function, positions);
      for (ReussirRcIncOp retain : retains)
        retain.erase();
      call.setCallee(clone.getName());
    }
  }

  mlir::ModuleOp module;
  mlir::SymbolTable symbols;
  BorrowAnalysis analysis;
  llvm::DenseMap<mlir::func::FuncOp, llvm::BitVector> traversals;
  llvm::StringMap<mlir::func::FuncOp> clones;
  llvm::StringMap<mlir::func::FuncOp> entries;
  llvm::DenseMap<mlir::func::FuncOp, Origin> origins;
  llvm::DenseMap<mlir::Operation *, const BorrowAnalysis::CallSite *> sites;
  // Calls in clones, mapped to the calls they copy.
  llvm::DenseMap<mlir::Operation *, mlir::func::CallOp> copies;
  llvm::SmallVector<std::pair<mlir::func::FuncOp, llvm::BitVector>> pending;
};

struct BorrowSpecializationPass
    : public impl::ReussirBorrowSpecializationPassBase<
          BorrowSpecializationPass> {
  using Base::Base;
  void runOnOperation() override {
    if (mlir::failed(BorrowSpecializer(getOperation()).run()))
      signalPassFailure();
  }
};
} // namespace

} // namespace reussir
