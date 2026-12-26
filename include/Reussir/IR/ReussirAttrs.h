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
/// This header file provides the definitions for the attributes used in the
/// Reussir dialect.
///
//===----------------------------------------------------------------------===//

#pragma once
#ifndef REUSSIR_IR_REUSSIRATTRS_H
#define REUSSIR_IR_REUSSIRATTRS_H

#include <mlir/IR/Attributes.h>
#include <mlir/IR/BuiltinAttributes.h>
#include <mlir/IR/Location.h>
#include <mlir/Support/LLVM.h>

#include "Reussir/IR/ReussirEnumAttrs.h"

#define GET_ATTRDEF_CLASSES
#include "Reussir/IR/ReussirAttrs.h.inc"

namespace reussir {

/// Returns the location of a function without its `DBGSubprogramAttr`. Use it
/// for an op that a pass adds to the function: with the attribute, the inliner
/// makes the op a call frame of the function.
mlir::Location withoutSubprogram(mlir::Location functionLoc);

/// Returns the fused location that describes a value as a source variable, or
/// null. The metadata is a `DBGLocalVarAttr` or a `DBGFuncArgAttr`. Each named
/// child is a declaration of the variable. The other child is the location of
/// the op that defines the value. It is absent if that location is unknown.
mlir::FusedLoc getVariableTag(mlir::Location loc);

/// Returns the location of an op without the variables that it describes.
mlir::Location withoutVariables(mlir::Location loc);

} // namespace reussir

#endif // REUSSIR_IR_REUSSIRATTRS_H
