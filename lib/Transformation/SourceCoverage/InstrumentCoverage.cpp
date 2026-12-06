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
/// This file implements `reussir-instrument-coverage`. The pass adds
/// `llvm.instrprof.increment` counters to functions. It writes the source
/// span of each counter into the `reussir.coverage.map` attribute.
///
//===----------------------------------------------------------------------===//

#include "Reussir/IR/Coverage.h"
#include "Reussir/IR/ReussirOps.h"
#include "Reussir/Transformation/Passes.h"

#include <llvm/ADT/DenseMap.h>
#include <llvm/ADT/SmallPtrSet.h>
#include <llvm/ADT/SmallString.h>
#include <llvm/ADT/TypeSwitch.h>
#include <llvm/IR/Intrinsics.h>
#include <llvm/ProfileData/InstrProf.h>
#include <llvm/Support/EndianStream.h>
#include <llvm/Support/xxhash.h>
#include <mlir/Dialect/Func/IR/FuncOps.h>
#include <mlir/Dialect/LLVMIR/LLVMDialect.h>
#include <mlir/Dialect/SCF/IR/SCF.h>
#include <mlir/IR/Builders.h>
#include <mlir/IR/SymbolTable.h>
#include <mlir/Interfaces/ControlFlowInterfaces.h>
#include <mlir/Pass/Pass.h>

namespace reussir {

#define GEN_PASS_DEF_REUSSIRINSTRUMENTCOVERAGEPASS
#include "Reussir/Transformation/Passes.h.inc"

namespace {

constexpr llvm::StringLiteral coverageMapAttr = "reussir.coverage.map";

/// A line and a column in a source file.
using Position = std::pair<unsigned, unsigned>;

Position startOf(mlir::FileLineColRange span) {
  return {span.getStartLine(), span.getStartColumn()};
}

Position endOf(mlir::FileLineColRange span) {
  return {span.getEndLine(), span.getEndColumn()};
}

mlir::FileLineColRange makeSpan(mlir::StringAttr file, Position start,
                                Position end) {
  return mlir::FileLineColRange::get(file, start.first, start.second, end.first,
                                     end.second);
}

/// Returns the smallest span that contains `lhs` and `rhs`.
mlir::FileLineColRange unite(mlir::FileLineColRange lhs,
                             mlir::FileLineColRange rhs) {
  return makeSpan(lhs.getFilename(), std::min(startOf(lhs), startOf(rhs)),
                  std::max(endOf(lhs), endOf(rhs)));
}

/// Returns the span in `loc` when it belongs to `file`, or a null range.
mlir::FileLineColRange fileSpan(mlir::Location loc, mlir::StringAttr file) {
  auto span = loc->findInstanceOf<mlir::FileLineColRange>();
  if (!span || span.getFilename() != file)
    return {};
  return span;
}

/// Returns true when `lhs` and `rhs` have the same line and column bounds.
/// Two equal spans can be different attributes, such as `1:2 to :3` and
/// `1:2 to 1:3`.
bool sameBounds(mlir::FileLineColRange lhs, mlir::FileLineColRange rhs) {
  return startOf(lhs) == startOf(rhs) && endOf(lhs) == endOf(rhs);
}

/// Returns true when `outer` contains `inner`.
bool contains(mlir::FileLineColRange outer, mlir::FileLineColRange inner) {
  return outer.getFilename() == inner.getFilename() &&
         startOf(outer) <= startOf(inner) && endOf(inner) <= endOf(outer);
}

/// Builds the increment of counter `index` of the function that `name`
/// names.
void buildIncrement(mlir::OpBuilder &builder, mlir::Location loc,
                    mlir::LLVM::GlobalOp name, uint64_t hash,
                    uint32_t numCounters, uint32_t index) {
  mlir::Value operands[] = {
      mlir::LLVM::AddressOfOp::create(builder, loc, name),
      mlir::LLVM::ConstantOp::create(builder, loc,
                                     builder.getI64IntegerAttr(hash)),
      mlir::LLVM::ConstantOp::create(builder, loc,
                                     builder.getI32IntegerAttr(numCounters)),
      mlir::LLVM::ConstantOp::create(builder, loc,
                                     builder.getI32IntegerAttr(index))};
  mlir::LLVM::CallIntrinsicOp::create(
      builder, loc,
      builder.getStringAttr(
          llvm::Intrinsic::getBaseName(llvm::Intrinsic::instrprof_increment)),
      operands);
}

/// A source region of a function and the counters that count it. A code
/// region has the counter `counter`. A gap region is a code region that gives
/// its count only to lines with no other region starting on them.
struct MappingRegion {
  mlir::FileLineColRange span;
  llvm::SmallVector<std::pair<llvm::StringRef, uint32_t>, 2> counters;
  bool gap = false;
};

/// The counters and the source regions of one function. The constructor scans
/// `function` once to record the operation structure and to aggregate each
/// region span bottom-up. Counter 0 counts the function entry. `emit` puts the
/// increments into the function.
class CoverageMap {
public:
  CoverageMap(mlir::func::FuncOp function, mlir::FileLineColRange span)
      : function(function), file(span.getFilename()) {
    addCodeRegion(addCounter(function.getBody().front(), span), span);
    llvm::raw_svector_ostream os(structuralBytes);
    llvm::support::endian::Writer writer(os, llvm::endianness::little);
    writeOpStructure(os, writer, function);
    analyzeRegion(function.getBody(), span, os, writer);
  }

  /// Adds a counter at the start of `block`, and returns its index. The
  /// increment gets the location `loc`.
  uint32_t addCounter(mlir::Block &block, mlir::Location loc) {
    counters.push_back({&block, loc});
    return counters.size() - 1;
  }

  /// Adds a code region that counter `counter` counts.
  void addCodeRegion(uint32_t counter, mlir::FileLineColRange span) {
    regions.push_back({span, {{"counter", counter}}});
  }

  /// Adds a gap region that counter `counter` counts.
  void addGapRegion(uint32_t counter, mlir::FileLineColRange span) {
    regions.push_back({span, {{"counter", counter}}, /*gap=*/true});
  }

  /// Adds a branch region for the condition at `span`. `trueCounter` counts
  /// the true results, and `falseCounter` counts the false results.
  void addBranchRegion(uint32_t trueCounter, uint32_t falseCounter,
                       mlir::FileLineColRange span) {
    regions.push_back(
        {span,
         {{"true_counter", trueCounter}, {"false_counter", falseCounter}}});
  }

  /// Returns the source file of the function.
  mlir::StringAttr getFile() const { return file; }

  /// Returns the precomputed span of `region` in `file`, or a null range. Ops
  /// with the span bounds of the parent op of `region` are excluded unless
  /// `withParentOps` is set.
  mlir::FileLineColRange regionSpan(mlir::Region &region,
                                    bool withParentOps = false) const {
    SpanPair spans = regionSpans.lookup(&region);
    return withParentOps ? spans.raw : spans.own;
  }

  /// Adds a counter at the start of the entry block of `region`, with the
  /// code region `span`. Returns nothing when `span` is null.
  std::optional<uint32_t> addRegion(mlir::Region &region,
                                    mlir::FileLineColRange span) {
    if (!span)
      return std::nullopt;
    uint32_t counter = addCounter(region.front(), span);
    addCodeRegion(counter, span);
    return counter;
  }

  /// Adds a counter at the start of the entry block of `region`. Its code
  /// region is the span of the ops in `region`. Returns the counter, or
  /// nothing when no op in `region` has a span in the file of the function.
  std::optional<uint32_t> addRegion(mlir::Region &region,
                                    bool withParentOps = false) {
    return addRegion(region, regionSpan(region, withParentOps));
  }

  /// Visits each nested op that holds regions in pre-order. A `skip` result
  /// skips the ops nested inside that op.
  void walkRegionOps(
      llvm::function_ref<mlir::WalkResult(mlir::Operation *)> callback) const {
    for (size_t i = 0; i < regionOps.size();) {
      if (callback(regionOps[i].op).wasSkipped())
        i = regionOps[i].skipIndex;
      else
        ++i;
    }
  }

  /// Puts the increments into the function and writes the
  /// `reussir.coverage.map` attribute. The global `name` holds `pgoName`.
  void emit(mlir::LLVM::GlobalOp name, llvm::StringRef pgoName) {
    mlir::OpBuilder builder(function.getContext());
    uint64_t functionHash = hash();
    for (auto [index, counter] : llvm::enumerate(counters)) {
      builder.setInsertionPointToStart(counter.block);
      buildIncrement(builder, counter.loc, name, functionHash, counters.size(),
                     index);
    }
    function->setAttr(
        coverageMapAttr,
        builder.getDictionaryAttr(
            {builder.getNamedAttr("hash",
                                  builder.getI64IntegerAttr(functionHash)),
             builder.getNamedAttr("name", builder.getStringAttr(pgoName)),
             builder.getNamedAttr("counters",
                                  builder.getI32IntegerAttr(counters.size())),
             builder.getNamedAttr("regions", regionsAttr(builder))}));
  }

private:
  struct Counter {
    mlir::Block *block;
    mlir::Location loc;
  };

  struct SpanPair {
    mlir::FileLineColRange own;
    mlir::FileLineColRange raw;
  };

  struct RegionOpEntry {
    mlir::Operation *op;
    size_t skipIndex;
  };

  static void writeString(llvm::raw_ostream &os,
                          llvm::support::endian::Writer &writer,
                          llvm::StringRef string) {
    writer.write<uint32_t>(string.size());
    os << string;
  }

  static void writeOpStructure(llvm::raw_ostream &os,
                               llvm::support::endian::Writer &writer,
                               mlir::Operation *op) {
    writeString(os, writer, op->getName().getStringRef());
    writer.write<uint32_t>(op->getNumRegions());
    for (mlir::Region &region : op->getRegions())
      writer.write<uint32_t>(region.getBlocks().size());
  }

  SpanPair analyzeRegion(mlir::Region &region,
                         mlir::FileLineColRange parentSpan,
                         llvm::raw_ostream &os,
                         llvm::support::endian::Writer &writer) {
    SpanPair total;
    auto foldOwn = [&](mlir::FileLineColRange s) {
      if (s && (!parentSpan || !sameBounds(s, parentSpan)))
        total.own = total.own ? unite(total.own, s) : s;
    };
    auto foldRaw = [&](mlir::FileLineColRange s) {
      if (s)
        total.raw = total.raw ? unite(total.raw, s) : s;
    };
    for (mlir::Block &block : region) {
      for (mlir::Operation &op : block) {
        writeOpStructure(os, writer, &op);
        mlir::FileLineColRange opSpan = fileSpan(op.getLoc(), file);
        foldRaw(opSpan);
        foldOwn(opSpan);
        if (op.getNumRegions() == 0)
          continue;
        size_t slot = regionOps.size();
        regionOps.push_back({&op, 0});
        for (mlir::Region &child : op.getRegions()) {
          SpanPair childSpan = analyzeRegion(child, opSpan, os, writer);
          regionSpans.try_emplace(&child, childSpan);
          foldRaw(childSpan.raw);
          foldOwn(childSpan.own);
        }
        regionOps[slot].skipIndex = regionOps.size();
      }
    }
    return total;
  }

  /// Returns a nonzero 60-bit `xxh3_64bits` of the counters, regions and
  /// operation structure of `function`, independent of source spans.
  uint64_t hash() {
    llvm::SmallString<256> bytes;
    llvm::raw_svector_ostream os(bytes);
    llvm::support::endian::Writer writer(os, llvm::endianness::little);
    writer.write<uint32_t>(counters.size());
    for (auto &region : regions) {
      writer.write<uint32_t>(region.counters.size());
      for (auto [name, counter] : region.counters) {
        writeString(os, writer, name);
        writer.write<uint32_t>(counter);
      }
      writer.write<uint8_t>(region.gap);
    }
    os << structuralBytes;
    // LLVM reserves the top 4 bits of FuncHash (bit 60 marks CS-PGO), and
    // llvm-cov reads a zero hash as the record of a function with no code.
    uint64_t digest = llvm::xxh3_64bits(bytes.str()) &
                      llvm::NamedInstrProfRecord::FUNC_HASH_MASK;
    return std::max<uint64_t>(digest, 1);
  }

  mlir::ArrayAttr regionsAttr(mlir::Builder &builder) {
    auto regionAttr = [&](MappingRegion &region) -> mlir::Attribute {
      llvm::SmallVector<mlir::NamedAttribute> entries;
      for (auto [name, counter] : region.counters)
        entries.push_back(
            builder.getNamedAttr(name, builder.getI32IntegerAttr(counter)));
      if (region.gap)
        entries.push_back(
            builder.getNamedAttr("kind", builder.getStringAttr("gap")));
      entries.push_back(builder.getNamedAttr("span", region.span));
      return builder.getDictionaryAttr(entries);
    };
    return builder.getArrayAttr(llvm::map_to_vector(regions, regionAttr));
  }

  mlir::func::FuncOp function;
  mlir::StringAttr file;
  llvm::SmallVector<Counter> counters;
  llvm::SmallVector<MappingRegion> regions;
  llvm::DenseMap<mlir::Region *, SpanPair> regionSpans;
  llvm::SmallVector<RegionOpEntry> regionOps;
  llvm::SmallString<256> structuralBytes;
};

/// Returns the end of the operands of `op`, such as the condition of an
/// `if` or the scrutinee of a `match`. An operand op with the span bounds of
/// `op` is lowered as part of `op`, so the scan looks through its operands.
std::optional<Position> operandsEnd(mlir::Operation *op,
                                    mlir::FileLineColRange span) {
  mlir::StringAttr file = span.getFilename();
  llvm::SmallVector<mlir::Operation *, 4> worklist = {op};
  llvm::SmallPtrSet<mlir::Operation *, 4> visited = {op};
  std::optional<Position> result;
  while (!worklist.empty()) {
    mlir::Operation *curr = worklist.pop_back_val();
    for (mlir::Value operand : curr->getOperands()) {
      mlir::Operation *def = operand.getDefiningOp();
      if (!def)
        continue;
      mlir::FileLineColRange operandSpan = fileSpan(def->getLoc(), file);
      if (!operandSpan)
        continue;
      if (sameBounds(operandSpan, span)) {
        if (def->getBlock() == op->getBlock() && visited.insert(def).second)
          worklist.push_back(def);
        continue;
      }
      if (contains(span, operandSpan))
        result = std::max(result, std::optional(endOf(operandSpan)));
    }
  }
  return result;
}

/// Fills the space around the code regions in `counted` with gap regions, as
/// clang does before `then` and `else`. llvm-cov gives a line with no other
/// region starting on it, such as `else {`, the count of the gap. Each gap
/// gets the counter of the region after it. The last gap gets the counter of
/// the last region and ends at the end of `op`.
void addGapRegions(
    CoverageMap &map, mlir::Operation *op,
    llvm::MutableArrayRef<std::pair<mlir::FileLineColRange, uint32_t>>
        counted) {
  mlir::FileLineColRange span = fileSpan(op->getLoc(), map.getFile());
  if (!span || counted.empty())
    return;
  // The regions of an op can be in a different order in the source.
  llvm::sort(counted, [](auto lhs, auto rhs) {
    return startOf(lhs.first) < startOf(rhs.first);
  });
  // A gap gives its count to the lines after the line where it starts. So
  // the first gap starts on the first line of `op`, after the operands. It
  // starts after the first column of `op`: the region that contains `op`
  // can start at that column, and llvm-cov ignores the start of a region
  // when a gap starts at the same position.
  Position from =
      std::max(Position(span.getStartLine(), span.getStartColumn() + 1),
               operandsEnd(op, span).value_or(Position()));
  for (auto [codeSpan, counter] : counted) {
    if (from < startOf(codeSpan))
      map.addGapRegion(counter,
                       makeSpan(map.getFile(), from, startOf(codeSpan)));
    from = std::max(from, endOf(codeSpan));
  }
  if (from < endOf(span))
    map.addGapRegion(counted.back().second,
                     makeSpan(map.getFile(), from, endOf(span)));
}

/// Gives a counter to each region of `op` that can run a different number of
/// times than `op`. A region that runs exactly once each time `op` runs has
/// the count of the parent region.
void instrumentRegionBranch(CoverageMap &map,
                            mlir::RegionBranchOpInterface op) {
  // scf.execute_region runs its region exactly once, but it gives no bounds.
  if (llvm::isa<mlir::scf::ExecuteRegionOp>(op))
    return;
  llvm::SmallVector<mlir::InvocationBounds> bounds;
  op.getRegionInvocationBounds(
      llvm::SmallVector<mlir::Attribute>(op->getNumOperands()), bounds);
  llvm::SmallVector<std::pair<mlir::FileLineColRange, uint32_t>> counted;
  for (auto [region, bound] : llvm::zip_equal(op->getRegions(), bounds)) {
    if (bound.getLowerBound() == 1 && bound.getUpperBound() == 1u)
      continue;
    mlir::FileLineColRange span = map.regionSpan(region);
    if (auto counter = map.addRegion(region, span))
      counted.emplace_back(span, *counter);
  }
  addGapRegions(map, op, counted);
}

/// Gives a counter to the body of `op`. The body runs each time that the
/// program calls the closure, not when the program makes the closure.
void instrumentClosure(CoverageMap &map, ReussirClosureCreateOp op) {
  // The body runs apart from the op that makes the closure. Thus the ops of
  // the body count, also when they have the location of that op.
  map.addRegion(op.getBody(), /*withParentOps=*/true);
}

/// Returns the span of the condition of `op` in `file`, or a null range. The
/// op that makes the condition must be strictly inside the span of `op`. If
/// the condition is held in a variable, it has no span here.
mlir::FileLineColRange conditionSpan(mlir::scf::IfOp op,
                                     mlir::StringAttr file) {
  mlir::FileLineColRange span = fileSpan(op.getLoc(), file);
  mlir::Operation *condition = op.getCondition().getDefiningOp();
  if (!span || !condition)
    return {};
  mlir::FileLineColRange result = fileSpan(condition->getLoc(), file);
  if (!result || sameBounds(result, span) || !contains(span, result))
    return {};
  return result;
}

/// Gives a counter to each branch of `op`. When the condition has a span, a
/// branch region counts it, and each branch gets a counter even when that
/// branch has no code span of its own.
void instrumentIf(CoverageMap &map, mlir::scf::IfOp op) {
  mlir::FileLineColRange condition = conditionSpan(op, map.getFile());
  if (!condition || op.getElseRegion().empty()) {
    instrumentRegionBranch(map, op);
    return;
  }
  llvm::SmallVector<std::pair<mlir::FileLineColRange, uint32_t>, 2> counted;
  auto addBranch = [&](mlir::Region &branch) {
    mlir::FileLineColRange span = map.regionSpan(branch);
    uint32_t counter = map.addCounter(
        branch.front(), span ? mlir::Location(span) : op.getLoc());
    if (span) {
      map.addCodeRegion(counter, span);
      counted.emplace_back(span, counter);
    }
    return counter;
  };
  uint32_t trueCounter = addBranch(op.getThenRegion());
  uint32_t falseCounter = addBranch(op.getElseRegion());
  map.addBranchRegion(trueCounter, falseCounter, condition);
  addGapRegions(map, op, counted);
}

/// Adds the counters of `op` to `map`. Add a case here for an op that needs
/// different counters. A case returns `skip` to keep the walk out of the
/// regions of the op.
mlir::WalkResult instrumentOp(CoverageMap &map, mlir::Operation *op) {
  return llvm::TypeSwitch<mlir::Operation *, mlir::WalkResult>(op)
      .Case<mlir::scf::IfOp>([&](auto ifOp) {
        instrumentIf(map, ifOp);
        return mlir::WalkResult::advance();
      })
      .Case<mlir::RegionBranchOpInterface>([&](auto branch) {
        instrumentRegionBranch(map, branch);
        return mlir::WalkResult::advance();
      })
      .Case<ReussirClosureCreateOp>([&](auto closure) {
        instrumentClosure(map, closure);
        return mlir::WalkResult::advance();
      })
      .Default([](mlir::Operation *) { return mlir::WalkResult::advance(); });
}

/// Returns the PGO name of `function`, as `llvm::getPGOFuncName` makes it.
/// `file` is the source file of the function.
std::string pgoFuncName(mlir::func::FuncOp function, llvm::StringRef file) {
  auto linkage =
      function->getAttrOfType<mlir::LLVM::LinkageAttr>("llvm.linkage");
  bool local =
      linkage && (linkage.getLinkage() == mlir::LLVM::Linkage::Internal ||
                  linkage.getLinkage() == mlir::LLVM::Linkage::Private);
  return llvm::getPGOFuncName(function.getSymName(),
                              local ? llvm::GlobalValue::InternalLinkage
                                    : llvm::GlobalValue::ExternalLinkage,
                              file);
}

/// Returns the private constant global that holds `pgoName`, and makes it
/// when the module does not have it.
mlir::LLVM::GlobalOp profileNameGlobal(mlir::SymbolTable &symbols,
                                       llvm::StringRef pgoName) {
  // Clang gives private linkage to the names of external and internal
  // functions.
  std::string symbol =
      llvm::getPGOFuncNameVarName(pgoName, llvm::GlobalValue::PrivateLinkage);
  if (auto global = symbols.lookup<mlir::LLVM::GlobalOp>(symbol))
    return global;
  auto module = llvm::cast<mlir::ModuleOp>(symbols.getOp());
  auto builder = mlir::OpBuilder::atBlockBegin(module.getBody());
  auto type =
      mlir::LLVM::LLVMArrayType::get(builder.getI8Type(), pgoName.size());
  auto global = mlir::LLVM::GlobalOp::create(
      builder, module.getLoc(), type, /*isConstant=*/true,
      mlir::LLVM::Linkage::Private, symbol, builder.getStringAttr(pgoName));
  symbols.insert(global);
  return global;
}

/// Instruments `function` when it has a body, a source span and coverage.
void instrumentFunction(mlir::func::FuncOp function,
                        mlir::SymbolTable &symbols) {
  // A function with the attribute has its counters already.
  if (function.isExternal() || function->hasAttr(coverageMapAttr) ||
      !coverageEnabled(function))
    return;
  // A kernel is StableHLO code for a device, so it cannot hold counters.
  if (function->hasAttr("reussir.kernel_function"))
    return;
  auto span = function.getLoc()->findInstanceOf<mlir::FileLineColRange>();
  if (!span)
    return;
  CoverageMap map(function, span);
  map.walkRegionOps([&](mlir::Operation *op) { return instrumentOp(map, op); });
  std::string pgoName = pgoFuncName(function, span.getFilename().getValue());
  map.emit(profileNameGlobal(symbols, pgoName), pgoName);
}

struct ReussirInstrumentCoveragePass
    : public impl::ReussirInstrumentCoveragePassBase<
          ReussirInstrumentCoveragePass> {
  using Base::Base;
  void runOnOperation() override {
    mlir::ModuleOp module = getOperation();
    mlir::SymbolTable symbols(module);
    for (auto function : llvm::to_vector(module.getOps<mlir::func::FuncOp>()))
      instrumentFunction(function, symbols);
  }
};

} // namespace
} // namespace reussir
