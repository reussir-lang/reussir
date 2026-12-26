//===----------------------------------------------------------------------===//
//
// Part of the Reussir Project, dual licensed under the Apache License v2.0 or
// the MIT License.
// See https://github.com/reussir-lang/reussir/blob/main/LICENSE for license
// information.
// SPDX-License-Identifier: Apache-2.0 OR MIT
//
//===----------------------------------------------------------------------===//

#include "Reussir/Analysis/RcLowerBoundAnalysis.h"
#include "Reussir/Analysis/EquivalenceAnalysis.h"
#include "Reussir/IR/ReussirDialect.h"

#include <immer/algorithm.hpp>
#include <mlir/Analysis/DataFlow/ConstantPropagationAnalysis.h>
#include <mlir/Analysis/DataFlow/DeadCodeAnalysis.h>
#include <mlir/Analysis/DataFlow/DenseAnalysis.h>
#include <mlir/IR/Matchers.h>
#include <mlir/Interfaces/CallInterfaces.h>
#include <mlir/Interfaces/ControlFlowInterfaces.h>
#include <optional>

using namespace mlir;

namespace reussir {
namespace {

using References = RcLowerBoundAnalysis::References;

References addReference(References references, Value value) {
  return std::move(references).update(value, [](unsigned count) {
    return count + 1;
  });
}

// The references that the function holds at one program point. No value
// means that the solver did not reach the point yet.
class HeldReferences : public dataflow::AbstractDenseLattice {
public:
  MLIR_DEFINE_EXPLICIT_INTERNAL_INLINE_TYPE_ID(HeldReferences)
  using AbstractDenseLattice::AbstractDenseLattice;

  ChangeResult join(const AbstractDenseLattice &rhs) override {
    const auto &incoming = static_cast<const HeldReferences &>(rhs).references;
    return incoming ? join(*incoming) : ChangeResult::NoChange;
  }

  // Takes the smaller number for each value. `immer::diff` goes only into
  // the parts that the two maps do not share, and each change keeps the
  // other parts of this map.
  ChangeResult join(const References &incoming) {
    if (!references) {
      references = incoming;
      return ChangeResult::Change;
    }
    References joined = *references;
    ChangeResult result = ChangeResult::NoChange;
    // A value that only `incoming` holds stays at zero here.
    auto onlyIncoming = [](const auto &) {};
    auto onlyHeld = [&](const auto &held) {
      joined = std::move(joined).erase(held.first);
      result = ChangeResult::Change;
    };
    auto inBoth = [&](const auto &held, const auto &other) {
      if (other.second >= held.second)
        return;
      joined = std::move(joined).set(held.first, other.second);
      result = ChangeResult::Change;
    };
    immer::diff(*references, incoming,
                immer::make_differ(onlyIncoming, onlyHeld, inBoth));
    references = std::move(joined);
    return result;
  }

  void print(raw_ostream &os) const override {
    if (!references) {
      os << "<not reached>";
      return;
    }
    for (const auto &[value, count] : *references)
      os << value << " : " << count << "\n";
  }

  std::optional<References> references;
};

// Whether `op` can neither release a reference nor pass one to other code.
// `rc.create` and `token.alloc` only fill a new object. A manual retain
// keeps the numbers, but its own reference is not counted: the program can
// give that reference to other code through a raw pointer.
bool keepsHeldReferences(Operation *op) {
  return leavesCountsAlone(op) || isUnsafeRcRetain(op) ||
         llvm::isa<ReussirRcCreateOp, ReussirTokenAllocOp>(op);
}

class HeldReferenceAnalysis
    : public dataflow::DenseForwardDataFlowAnalysis<HeldReferences> {
public:
  using DenseForwardDataFlowAnalysis::DenseForwardDataFlowAnalysis;

  LogicalResult visitOperation(Operation *op, const HeldReferences &before,
                               HeldReferences *after) override {
    if (!before.references)
      return success();
    References held;
    if (keepsHeldReferences(op))
      held = *before.references;
    if (auto inc = llvm::dyn_cast<ReussirRcIncOp>(op);
        inc && !inc.getUnsafe() && inc.isSingleAcquire())
      held = addReference(std::move(held), inc.getRcPtr());
    if (auto create = llvm::dyn_cast<ReussirRcCreateOp>(op))
      held = addReference(std::move(held), create->getResult(0));
    propagateIfChanged(after, after->join(held));
    return success();
  }

  // The callee can release each reference that it can reach. Its results
  // are owned by the caller.
  void visitCallControlFlowTransfer(CallOpInterface call,
                                    dataflow::CallControlFlowAction,
                                    const HeldReferences &before,
                                    HeldReferences *after) override {
    if (!before.references)
      return;
    References held;
    for (Value result : call->getResults())
      if (llvm::isa<RcType>(result.getType()))
        held = addReference(std::move(held), result);
    propagateIfChanged(after, after->join(held));
  }

protected:
  // The function owns one reference to each counted parameter that is not
  // borrowed. Each other entry point starts without references.
  void setToEntryState(HeldReferences *lattice) override {
    References held;
    LatticeAnchor::ParentTy anchor = lattice->getAnchor();
    auto *point = llvm::dyn_cast_if_present<ProgramPoint *>(anchor);
    Block *block = point ? point->getBlock() : nullptr;
    if (block && point->getPoint() == block->begin() && block->isEntryBlock() &&
        llvm::isa_and_present<func::FuncOp>(block->getParentOp()))
      for (BlockArgument argument : block->getArguments())
        if (llvm::isa<RcType>(argument.getType()) &&
            !isBorrowedArgument(argument))
          held = addReference(std::move(held), argument);
    propagateIfChanged(lattice, lattice->join(held));
  }
};

bool mustAlias(AliasAnalysis &aliasAnalysis, Value lhs, Value rhs) {
  return aliasAnalysis.alias(lhs, rhs) == AliasResult::MustAlias;
}

// The box that holds `value` in its immutable storage, or null.
Value getHolder(Value value) {
  auto load = value.getDefiningOp<ReussirRefLoadOp>();
  return load ? getImmutableStorageBox(load.getRef()) : Value();
}

// Whether `value` is a member of `box` or of one of its members. A member
// is a different object than its box, because the storage is immutable.
bool isMemberOf(Value value, Value box, AliasAnalysis &aliasAnalysis) {
  for (Value holder = getHolder(value); holder; holder = getHolder(holder))
    if (mustAlias(aliasAnalysis, holder, box))
      return true;
  return false;
}

} // namespace

RcLowerBoundAnalysis::RcLowerBoundAnalysis(func::FuncOp function) {
  DataFlowSolver solver(DataFlowConfig().setInterprocedural(false));
  solver.load<dataflow::DeadCodeAnalysis>();
  solver.load<HeldReferenceAnalysis>();
  // The dead code analysis needs a constant state for each control-flow
  // operand. A constant propagation run is not necessary here: give each
  // operand its literal constant or the unknown state.
  function->walk([&](Operation *op) {
    if (!llvm::isa<BranchOpInterface, RegionBranchOpInterface,
                   RegionBranchTerminatorOpInterface>(op))
      return;
    for (Value operand : op->getOperands()) {
      Attribute constant;
      matchPattern(operand, m_Constant(&constant));
      (void)solver
          .getOrCreateState<dataflow::Lattice<dataflow::ConstantValue>>(operand)
          ->join(dataflow::ConstantValue(constant, nullptr));
    }
  });
  if (failed(solver.initializeAndRun(function)))
    return;
  function->walk([&](ReussirRcFetchSubOp release) {
    const auto *state = solver.lookupState<HeldReferences>(
        solver.getProgramPointBefore(release));
    if (state && state->references)
      heldBefore[release] = *state->references;
  });
}

unsigned RcLowerBoundAnalysis::boundAfter(ReussirRcFetchSubOp release,
                                          Value value,
                                          AliasAnalysis &aliasAnalysis) const {
  unsigned bound = 0;
  if (auto found = heldBefore.find(release); found != heldBefore.end())
    for (const auto &[held, count] : found->second)
      if (mustAlias(aliasAnalysis, held, value))
        bound += count;
  // The release gives up one reference to its box. A counted reference to
  // an object of the same type can be that reference under a different
  // name, unless the object is a member of the box.
  Value released = release.getRcPtr();
  if (bound > 0 && value.getType() == released.getType() &&
      !isMemberOf(value, released, aliasAnalysis))
    --bound;
  if (isBorrowedArgument(value))
    return bound + 1;
  Value holder = getHolder(value);
  if (holder && boundAfter(release, holder, aliasAnalysis) > 0)
    ++bound;
  return bound;
}

// The dataflow counted the retain under `value` itself, or not at all.
void RcLowerBoundAnalysis::retainMovedAfter(ReussirRcFetchSubOp release,
                                            Value value) {
  auto found = heldBefore.find(release);
  if (found == heldBefore.end())
    return;
  References &held = found->second;
  const unsigned *count = held.find(value);
  if (!count)
    return;
  if (*count == 1)
    held = std::move(held).erase(value);
  else
    held = std::move(held).set(value, *count - 1);
}

} // namespace reussir
