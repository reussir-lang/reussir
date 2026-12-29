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
/// This header file provides the definitions for operations used in the Reussir
/// dialect.
///
//===----------------------------------------------------------------------===//

#pragma once
#ifndef REUSSIR_IR_REUSSIROPS_H
#define REUSSIR_IR_REUSSIROPS_H

#include <llvm/ADT/STLFunctionalExtras.h>
#include <llvm/IR/Module.h>
#include <mlir/Bytecode/BytecodeOpInterface.h>
#include <mlir/Dialect/Arith/IR/Arith.h>
#include <mlir/Dialect/Func/IR/FuncOps.h>
#include <mlir/Dialect/LLVMIR/LLVMAttrs.h>
#include <mlir/Dialect/Ptr/IR/PtrTypes.h>
#include <mlir/Dialect/SCF/IR/SCF.h>
#include <mlir/IR/Builders.h>
#include <mlir/IR/BuiltinOps.h>
#include <mlir/IR/SymbolTable.h>
#include <mlir/Interfaces/ControlFlowInterfaces.h>
#include <mlir/Interfaces/InferTypeOpInterface.h>
#include <mlir/Interfaces/LoopLikeInterface.h>
#include <mlir/Interfaces/SideEffectInterfaces.h>

#include "Reussir/IR/ReussirAttrs.h"
#include "Reussir/IR/ReussirEnumAttrs.h"
#include "Reussir/IR/ReussirInterfaces.h"
#include "Reussir/IR/ReussirTypes.h"

#define GET_OP_CLASSES
#include "Reussir/IR/ReussirOps.h.inc"

namespace reussir {

//===----------------------------------------------------------------------===//
// inheritSanitizerPassthrough
//===----------------------------------------------------------------------===//
//
// When a build targets sanitizers, codegen stamps the module with this
// attribute — an array of the LLVM sanitizer function-attribute strings
// (e.g. "sanitize_address", "sanitize_thread") — and annotates every function
// it emits with the same strings via `passthrough` (mirrored in
// crates/reussir-codegen/src/lower/mod.rs). LLVM's sanitizer passes only
// instrument plain memory accesses in functions carrying the attribute, so
// every pass that CREATES a function after codegen (outlined closure bodies,
// outlined drop/acquire glue, trampolines) must call this helper on it, or
// the new function's accesses would silently escape instrumentation.
//
//===----------------------------------------------------------------------===//
inline constexpr llvm::StringRef kMustTailCallAttr = "reussir.musttail";
inline constexpr llvm::StringRef kSanitizeAttr = "reussir.sanitize";

// The marks of a `#[cold]` function on its `func.func`. FuncToLLVM moves
// `llvm.cold` to the `llvm.func`, but it drops the `LLVM::CConvAttr` in
// `llvm.CConv`: `reussir-convert-to-llvm` sets the convention of the function
// and of its calls, if the target supports it.
inline constexpr llvm::StringRef kColdAttr = "llvm.cold";
inline constexpr llvm::StringRef kCConvAttr = "llvm.CConv";

// Whether `op` is a manual count change (`unsafe` on `rc.inc`/`rc.dec`, or on
// the `rc.fetch`/`rc.fetch_sub` of an expanded manual release). Ownership
// optimizations must neither remove it nor pair it with a different count
// change. A pass that has no rule for a manual retain (`isUnsafeRcRetain`)
// also moves no count change across it.
// *agentic-note*: design-manual-count-change
inline bool isUnsafeRcOperation(mlir::Operation *op) {
  if (auto inc = llvm::dyn_cast<ReussirRcIncOp>(op))
    return inc.getUnsafe();
  if (auto dec = llvm::dyn_cast<ReussirRcDecOp>(op))
    return dec.getUnsafe();
  if (auto fetch = llvm::dyn_cast<ReussirRcFetchOp>(op))
    return fetch.getUnsafe();
  if (auto fetchSub = llvm::dyn_cast<ReussirRcFetchSubOp>(op))
    return fetchSub.getUnsafe();
  return false;
}

// Whether `op` is a manual retain. It releases no reference, so a different
// retain can move past it, and a retain and a release on its two sides can
// cancel.
inline bool isUnsafeRcRetain(mlir::Operation *op) {
  auto inc = llvm::dyn_cast<ReussirRcIncOp>(op);
  return inc && inc.getUnsafe();
}

// Whether `op` is a manual release, or a part of its expanded form. It can
// free its object as each release can, so no retain moves past it.
inline bool isUnsafeRcRelease(mlir::Operation *op) {
  return isUnsafeRcOperation(op) && !llvm::isa<ReussirRcIncOp>(op);
}

// Appends the module's sanitizer attribute strings (if any) to `func`'s
// passthrough list. `func` may be a `func.func` (discardable
// `llvm.passthrough`, folded into the inherent form by the func-to-llvm
// conversion) or an `llvm.func` (inherent `passthrough`).
void inheritSanitizerPassthrough(mlir::ModuleOp moduleOp,
                                 mlir::Operation *func);

//===----------------------------------------------------------------------===//
// emitOwnershipAcquisition
//===----------------------------------------------------------------------===//
//
// This function emits the ownership acquisition for the given value. The input
// value can either be a reference or a rc pointer. Delta defaults to one.
// If another type is provided,
// the function returns failure.
// - When RC value is passed in, the function emits a RcInc operation.
// - When Reference value is passed in, the function checks the following:
//   + if the reference points to a rc pointer, then the function loads it and
//     recursively apply ownership acquisition.
//   + if the reference points to a record, then the function spills it to get a
//     reference and recursively apply ownership acquisition. For variant types,
//     the function emits a RecordDispatch operation and continue the process
//     for each variant by recursively calling emitOwnershipAcquisition in
//     corresponding regions.
//   + otherwise, the function is a no-op.
//
//===----------------------------------------------------------------------===//
/// Emit the reference-count decrement test for a shared RC box `rcPtr`.
/// An atomic box subtracts with one `rc.fetch_sub` and branches only when the
/// previous count was 1. A normal box loads with `rc.fetch`, branches on count
/// 1, and stores `count - 1` on the shared `else` branch.
mlir::scf::IfOp emitRcReleaseBranch(
    mlir::OpBuilder &builder, mlir::Location loc, mlir::Value rcPtr,
    llvm::function_ref<void(mlir::OpBuilder &, mlir::Location)> emitOnLast);

mlir::LogicalResult emitOwnershipAcquisition(mlir::Value value,
                                             mlir::OpBuilder &builder,
                                             mlir::Location loc,
                                             mlir::Value delta = {});

// Retains an `!rcgmp.mpz` handle `delta` times (once when `delta` is null), or
// releases one reference to it. Only valid for values whose type satisfies
// `isRCGMPIntegerType`.
void emitRCGMPRetain(mlir::OpBuilder &builder, mlir::Location loc,
                     mlir::Value value, mlir::Value delta = {});
void emitRCGMPRelease(mlir::OpBuilder &builder, mlir::Location loc,
                      mlir::Value value);

// The `!rcgmp.mpz` handle that `op` retains or releases when `op` is a single
// retain or a release of one; null otherwise.
mlir::Value getRCGMPRetainedValue(mlir::Operation *op);
mlir::Value getRCGMPReleasedValue(mlir::Operation *op);

// Whether `op` leaves every count and every stored value alone: it only
// adds references, adds to a coverage counter, or at most reads memory.
// Region-holding ops and calls do not qualify.
bool leavesCountsAlone(mlir::Operation *op);

/// The memref type `reussir.array.view` produces for an array: identity
/// layout for a static shape, a fully dynamic strided layout for a
/// dynamic-extent one (the box header carries the strided encoding).
mlir::MemRefType getArrayViewMemRefType(ArrayType arrayType);

/// The memref type `reussir.array.project` produces for a non-final
/// dimension of `viewType`: rank-reducing subview inference preserves known
/// strides and accounts for a dynamic leading index in the offset. Also
/// supports rank-one inputs, returning the rank-zero view used by the bridge.
mlir::MemRefType getProjectedArrayViewType(mlir::MemRefType viewType);

/// Traverses a Reussir array view and invokes `emitElement` with a reference
/// to each element. Small static shapes are unrolled; other shapes use an
/// `scf.for` nest with constants for static bounds and `memref.dim` for dynamic
/// bounds.
mlir::LogicalResult emitArrayElementTraversal(
    mlir::Value view, mlir::OpBuilder &builder, mlir::Location loc,
    llvm::function_ref<mlir::LogicalResult(mlir::OpBuilder &, mlir::Location,
                                           mlir::Value)>
        emitElement,
    AtomicKind atomic = AtomicKind::normal);

//===----------------------------------------------------------------------===//
// createDtorIfNotExists
//===----------------------------------------------------------------------===//
//
// Creates a destructor function for the given record type if it doesn't already
// exist. The destructor takes a reference to the record type and performs the
// drop operation. Returns the existing destructor if one is already present.
//
//===----------------------------------------------------------------------===//
// `kind` is the atomic context the glue is dropped from: the glue's argument
// reference carries it, and the expanded body derives member links from it
// (whole-subtree rule), so each kind gets its own outlined symbol.
// A caller doing many glue lookups can supply a collection to reuse the
// module's symbol table. Newly created glue is registered in that table.
// The caller must keep it consistent with any other symbol mutations.
mlir::func::FuncOp
createDtorIfNotExists(mlir::ModuleOp moduleOp, RecordType type,
                      mlir::OpBuilder &builder,
                      AtomicKind kind = AtomicKind::normal,
                      mlir::SymbolTableCollection *symbols = nullptr);

// Preserve a saved drop order, reject conflicting options, or default to
// forward.
mlir::LogicalResult resolveDropOrder(mlir::ModuleOp module,
                                     llvm::StringRef configured);

//===----------------------------------------------------------------------===//
// emitOwnershipAcquisitionFuncIfNotExists
//===----------------------------------------------------------------------===//
//
// Creates a function that performs ownership acquisition for the given
// record type if it doesn't already exist. The function takes a reference to
// the type and an index delta and performs the acquisition operation. Returns
// the existing function if one is already present. The RecordType must be a
// named type. Named record members of compounds call their own acquire glue
// so shared aggregate DAGs do not duplicate member bodies. `symbols` follows
// the contract of createDtorIfNotExists, including nested glue insertions.
//
//===----------------------------------------------------------------------===//
mlir::func::FuncOp emitOwnershipAcquisitionFuncIfNotExists(
    mlir::ModuleOp moduleOp, RecordType type, mlir::OpBuilder &builder,
    AtomicKind kind = AtomicKind::normal,
    mlir::SymbolTableCollection *symbols = nullptr);

//===----------------------------------------------------------------------===//

// gatherCompiledModules

//===----------------------------------------------------------------------===//

//

// Gathers all the compiled modules from the polymorphic FFI operations.

//

//===----------------------------------------------------------------------===//

// Qualify compiler-owned foreign symbols after their LLVM modules are linked.
void qualifyFfiSymbols(mlir::ModuleOp module, llvm::Module &translated);

// Every gathered module is stamped with `dataLayout` and, when it is
// non-empty, `targetTriple` — the destination module's own spelling of the
// machine, which rustc-produced bitcode need not share (see the comment at
// the definition).
std::unique_ptr<llvm::Module>
gatherCompiledModules(mlir::ModuleOp moduleOp, llvm::LLVMContext &context,
                      llvm::StringRef dataLayout,
                      llvm::StringRef targetTriple = {});

constexpr llvm::StringRef REUSSIR_EXPANDED_ENSURE_ATTR =
    "reussir.expanded_ensure";

// Execute this decrement's release without deferring it again.
inline constexpr llvm::StringLiteral REUSSIR_NO_DEFER = "reussir.no_defer";

// Marks an outlined drop helper for a locked cell.
inline constexpr llvm::StringLiteral REUSSIR_LOCKED_DROP =
    "reussir.locked_drop";

// Cleanup entry points whose bodies may join an active worklist scope.
inline constexpr llvm::StringLiteral REUSSIR_CLOSURE_DROP =
    "reussir.closure_drop";
inline constexpr llvm::StringLiteral REUSSIR_FOREIGN_DROP =
    "reussir.foreign_drop";

// WorklistRoleAttr recording a generated helper's purpose and drop order.
inline constexpr llvm::StringLiteral REUSSIR_WORKLIST_ROLE =
    "reussir.worklist_role";
} // namespace reussir

#endif // REUSSIR_IR_REUSSIROPS_H
