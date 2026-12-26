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
/// This file implements the attributes used in the Reussir dialect.
///
//===----------------------------------------------------------------------===//

#include "Reussir/IR/ReussirAttrs.h"
#include "Reussir/IR/ReussirDialect.h"

#include <llvm/ADT/TypeSwitch.h>
#include <mlir/IR/Attributes.h>
#include <mlir/IR/DialectImplementation.h>
#include <mlir/Parser/Parser.h>

#define GET_ATTRDEF_CLASSES
#include "Reussir/IR/ReussirAttrs.cpp.inc"

namespace reussir {

namespace {
mlir::LogicalResult
verifyCoverageSpan(llvm::function_ref<mlir::InFlightDiagnostic()> emitError,
                   mlir::FileLineColRange span) {
  if (!span)
    return emitError() << "expected a source span";
  if (std::pair(span.getStartLine(), span.getStartColumn()) >
      std::pair(span.getEndLine(), span.getEndColumn()))
    return emitError() << "a region ends before it starts";
  return mlir::success();
}
} // namespace

mlir::LogicalResult CoverageRegionAttr::verify(
    llvm::function_ref<mlir::InFlightDiagnostic()> emitError,
    CoverageRegionKind /*kind*/, uint32_t /*counter*/,
    mlir::FileLineColRange span) {
  return verifyCoverageSpan(emitError, span);
}

mlir::LogicalResult CoverageBranchAttr::verify(
    llvm::function_ref<mlir::InFlightDiagnostic()> emitError,
    uint32_t /*trueCounter*/, uint32_t /*falseCounter*/,
    mlir::FileLineColRange span) {
  return verifyCoverageSpan(emitError, span);
}

mlir::LogicalResult CoverageMapAttr::verify(
    llvm::function_ref<mlir::InFlightDiagnostic()> emitError,
    mlir::StringAttr name, uint64_t /*hash*/, uint32_t counters,
    mlir::ArrayAttr regions) {
  if (!name)
    return emitError() << "expected a function PGO name";
  if (!regions)
    return emitError() << "expected a regions array";
  for (mlir::Attribute element : regions) {
    if (auto region = llvm::dyn_cast<CoverageRegionAttr>(element)) {
      if (region.getCounter() >= counters)
        return emitError() << "a counter is not less than 'counters'";
      continue;
    }
    if (auto branch = llvm::dyn_cast<CoverageBranchAttr>(element)) {
      if (branch.getTrueCounter() >= counters ||
          branch.getFalseCounter() >= counters)
        return emitError() << "a counter is not less than 'counters'";
      continue;
    }
    return emitError() << "expected '#reussir.coverage_region' or "
                          "'#reussir.coverage_branch'";
  }
  return mlir::success();
}

mlir::Location withoutSubprogram(mlir::Location functionLoc) {
  auto fused =
      llvm::dyn_cast<mlir::FusedLocWith<DBGSubprogramAttr>>(functionLoc);
  if (!fused)
    return functionLoc;
  return mlir::FusedLoc::get(functionLoc.getContext(), fused.getLocations());
}

mlir::FusedLoc getVariableTag(mlir::Location loc) {
  auto fused = llvm::dyn_cast<mlir::FusedLoc>(loc);
  if (fused && llvm::isa_and_nonnull<DBGLocalVarAttr, DBGFuncArgAttr>(
                   fused.getMetadata()))
    return fused;
  return {};
}

mlir::Location withoutVariables(mlir::Location loc) {
  while (mlir::FusedLoc tag = getVariableTag(loc)) {
    llvm::ArrayRef<mlir::Location> children = tag.getLocations();
    const auto *position =
        llvm::find_if_not(children, llvm::IsaPred<mlir::NameLoc>);
    if (position == children.end())
      return mlir::UnknownLoc::get(loc.getContext());
    loc = *position;
  }
  return loc;
}

//===----------------------------------------------------------------------===//
// ReussirDialect Attributes Registration
//===----------------------------------------------------------------------===//

mlir::Attribute ReussirDialect::parseAttribute(mlir::DialectAsmParser &parser,
                                               mlir::Type type) const {
  llvm::SMLoc typeLoc = parser.getCurrentLocation();
  llvm::StringRef mnemonic;
  mlir::Attribute genAttr;
  mlir::OptionalParseResult parseResult =
      generatedAttributeParser(parser, &mnemonic, type, genAttr);
  if (parseResult.has_value())
    return genAttr;
  parser.emitError(typeLoc, "unknown attribute in Reussir dialect");
  return {};
}

void ReussirDialect::printAttribute(mlir::Attribute attr,
                                    mlir::DialectAsmPrinter &os) const {
  if (failed(generatedAttributePrinter(attr, os)))
    llvm_unreachable("unexpected Reussir attribute kind");
}

void ReussirDialect::registerAttributes() {
  addAttributes<
#define GET_ATTRDEF_LIST
#include "Reussir/IR/ReussirAttrs.cpp.inc"
      >();
}
} // namespace reussir
