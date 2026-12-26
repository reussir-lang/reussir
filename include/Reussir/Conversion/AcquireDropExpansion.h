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
/// This header file provides expansion patterns for Reussir acquire and drop
/// operations.
///
//===----------------------------------------------------------------------===//

#pragma once

#ifndef REUSSIR_CONVERSION_ACQUIREDROPEXPANSION_H
#define REUSSIR_CONVERSION_ACQUIREDROPEXPANSION_H

#include <llvm/ADT/DenseMap.h>
#include <mlir/Dialect/Func/IR/FuncOps.h>
#include <mlir/IR/Builders.h>
#include <mlir/IR/SymbolTable.h>
#include <mlir/Pass/Pass.h>
#include <mlir/Transforms/DialectConversion.h>
#include <tuple>

#include "Reussir/Conversion/Passes.h"
#include "Reussir/IR/ReussirTypes.h"

namespace reussir {

// The symbol tables of one expansion run, with the worklist glue already
// resolved in them by module, signature and role.
struct DropGlueSymbols {
  using GlueKey =
      std::tuple<mlir::ModuleOp, mlir::FunctionType, WorklistRoleAttr>;
  mlir::SymbolTableCollection tables;
  llvm::DenseMap<GlueKey, mlir::func::FuncOp> worklistGlue;
};

// `symbols` holds the symbol tables the outlined glue is looked up in (see
// `createDtorIfNotExists`); it must outlive the patterns.
void populateAcquireDropExpansionConversionPatterns(
    mlir::RewritePatternSet &patterns, bool outlineRecord,
    DropGlueSymbols &symbols, bool tailRecursiveDrops = true);

} // namespace reussir

#endif // REUSSIR_CONVERSION_ACQUIREDROPEXPANSION_H
