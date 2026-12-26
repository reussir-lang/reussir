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
/// A lower bound on the reference count of an object after the release of an
/// atomic box.
///
/// After an `rc.fetch_sub`, a different thread can free the box and release
/// each member. That thread can release only the references that the box
/// holds. The count of an object thus stays at or above the number of
/// references that are out of reach of other threads.
///
/// A forward dataflow over one function counts these references. At each
/// program point, it keeps for each counted value the number of references
/// that the function made or received and that no operation can have released
/// since:
///   - `rc.inc` adds one reference. An owned parameter, a call result and
///     the result of `rc.create` start with one reference.
///   - An operation that only reads, computes, retains or builds a new
///     object keeps all numbers. Each other operation clears them, because it
///     can release a reference or pass one to other code. A manual retain
///     keeps the numbers and is not counted.
///   - A merge point takes the smaller number.
/// A move of a reference into a new object keeps the number: the function
/// then holds the reference through that object.
///
/// Two more references are known without the dataflow:
///   - a borrowed parameter, because the caller keeps its reference; and
///   - a value loaded from the immutable storage of a box, while the count
///     of that box stays positive: the box then keeps its reference.
///
/// *agentic-note*: design-rc-lower-bound
///
//===----------------------------------------------------------------------===//

#pragma once
#ifndef REUSSIR_ANALYSIS_RCLOWERBOUNDANALYSIS_H
#define REUSSIR_ANALYSIS_RCLOWERBOUNDANALYSIS_H

#include <immer/map.hpp>
#include <llvm/ADT/DenseMap.h>
#include <mlir/Analysis/AliasAnalysis.h>
#include <mlir/Dialect/Func/IR/FuncOps.h>

#include "Reussir/IR/ReussirOps.h"

namespace reussir {

class RcLowerBoundAnalysis {
public:
  struct ValueHash {
    size_t operator()(mlir::Value value) const {
      return mlir::hash_value(value);
    }
  };
  /// The number of held references for each counted value. The map is
  /// persistent: the maps of two program points share their equal parts.
  using References = immer::map<mlir::Value, unsigned, ValueHash>;

  explicit RcLowerBoundAnalysis(mlir::func::FuncOp function);

  /// A lower bound on the count of the object of `value` after `release`
  /// ran. The bound holds for each interleaving with other threads.
  unsigned boundAfter(ReussirRcFetchSubOp release, mlir::Value value,
                      mlir::AliasAnalysis &aliasAnalysis) const;

  /// Records that one retain of `value` moved from before `release` to
  /// after it. Later queries count one reference less.
  void retainMovedAfter(ReussirRcFetchSubOp release, mlir::Value value);

private:
  // The references that the function holds before each `rc.fetch_sub`.
  llvm::DenseMap<mlir::Operation *, References> heldBefore;
};

} // namespace reussir

#endif // REUSSIR_ANALYSIS_RCLOWERBOUNDANALYSIS_H
