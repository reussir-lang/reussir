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
/// Uniqueness-carrying analysis and `.unique` specialization.
///
/// # The claim
///
/// A function *carries uniqueness* when every rc-typed result it returns is,
/// on every path, either **fresh** (produced by an `rc.create*` whose count
/// is initialized to 1 and never shared afterwards) or **carried** (one of
/// the function's own rc arguments, passed through unshared). The payoff:
/// at a call site where every carried argument is *itself* proven unique,
/// the results are unique too — so a directly self-recursive carrying
/// function can run a specialized `.unique` clone that asserts argument
/// uniqueness at entry (`rc.assume_unique`, an `llvm.assume(count == 1)`
/// after lowering), letting the reuse machinery take unique fast paths
/// through the whole recursion.
///
/// # Provenance lattice
///
/// Per rc value: `Unknown` (top) or a pair `{fresh, carriedArgs}` meaning
/// "on some path this is a fresh create / argument i". Join is the pointwise
/// union: the value is unique iff every contributor is, so a joined value is
/// proven unique under an assumption set exactly when *all* its carried bits
/// are assumed (freshness needs no assumption). `Unknown` stands for a
/// contributor of unknown provenance (a field load, an opaque call, a shared
/// value): it is never unique and absorbs the join, since a value that is
/// unknown on one path and fresh on another is not unique. The empty pair
/// (no fresh bit, no argument) is bottom, the identity of the join: no value
/// reaches this point (yet) — the start of a join over arms, and the
/// optimistic start of a function summary in the fixpoint below. A value
/// that is never a shared heap cell is bottom too: the poison of an
/// unreachable arm and a nullary constructor's tagged immediate.
///
/// # Sharing discipline (the part provenance alone cannot see)
///
/// Freshness at the definition does not survive sharing: a created value
/// that is also retained elsewhere (`rc.inc`, a second consuming user)
/// reaches the recursive call with count > 1, and asserting uniqueness on
/// it would be undefined behavior. Provenance is therefore *disqualified*
/// (demoted to `Unknown`) when the value has any retaining user, or more
/// than one consuming user. Forwarding terminators (`scf.yield`,
/// `reussir.scf.yield`, `func.return`) and read-only observers (`rc.borrow`,
/// `rc.fetch`, `rc.is_unique`, `rc.assume_unique`) do not count: forwards
/// sit on mutually exclusive paths (their sharing is checked at the level of
/// the forwarded result), and reads do not retain. This is conservative —
/// consuming uses on mutually exclusive paths are also rejected — but it is
/// what makes the entry assumption sound without a path-sensitive count
/// analysis. The frontend's ownership discipline guarantees any genuine
/// sharing materializes as an explicit `rc.inc`, which this check sees.
///
/// # Control flow
///
/// Region results are traced only through operations whose results are
/// *exhaustively* defined by their regions' yields: `scf.if`,
/// `scf.index_switch`, `scf.execute_region`, and `reussir.record.dispatch`.
/// `scf.for` results are deliberately Unknown: they may come from the *init*
/// operands on a zero-trip count, a path the yield-only join would miss.
/// `scf.while` follows the loop rules below. `reussir.array.with_unique_view`
/// is fresh only in its implicit-result form (an empty yield returns the
/// uniquified array itself, count 1 by construction); an explicit yield is
/// traced like any other forward.
///
/// # Loops
///
/// A counted member of the state of an `scf.while` is a counted block
/// argument, or a counted field that `reussir.record.extract` reads from the
/// argument through `[value]` records. Each member gets a bit after the
/// argument bits. The bit means that the member is unique when its region
/// starts.
///
/// The pass finds the largest set S of members with these properties:
///   - the condition forwards the member unchanged;
///   - the uses of the member in the condition keep no reference to it;
///   - the initial value is unique under the assumptions before the loop;
///   - the body yields for the member a fresh value, an immediate, or a
///     member in S that the body forwards once.
/// It starts from all members and removes the members that fail until no
/// member fails. By induction over the iterations, each member in S is unique
/// when each region starts. A loop that runs zero times returns the initial
/// values, which the third rule covers. The pass asserts S with
/// `reussir.rc.assume_unique` at the start of both regions. A loop result is
/// unique when the initial values of all members in S are unique.
///
/// The uses of a member are counted over all extracts of it. A retain, a
/// release, a read, and a release of the whole state through
/// `reussir.ref.spilled` and `reussir.ref.drop` keep the count. Any other use
/// consumes the member, and at most one consumer is allowed. The ownership
/// discipline releases or consumes each retained reference before the region
/// ends, so the one consumer gets the only reference. A consumer in a loop
/// below the definition of the value can run more than once, so it counts as
/// sharing.
///
/// # Fixpoint
///
/// Function summaries start at bottom (a declaration's at `Unknown`: its
/// body is not visible) and are recomputed from the previous round until
/// stable — a Kleene iteration of a monotone map (joins only
/// accumulate bits, bounded by the argument count), so it terminates at the
/// least fixpoint. Optimism about recursion is sound coinductively: any
/// value a terminating execution actually returns is produced by a finite
/// chain of creates/argument passes, which some iteration covers.
///
/// # Specialization
///
/// For each carrying, directly self-recursive function, the set of provable
/// assumption vectors is closed off: starting from the empty assumption,
/// each self call contributes the argument subset it can prove, and each
/// discovered subset is re-run (the clone bodies are copies of the base, so
/// walking the base under the subset's assumptions is equivalent). Each
/// subset gets one clone (`f.unique` when it is the only one, else
/// `f.unique_<bits>`), marked private/internal and tagged
/// `reussir.unique_clone`; debug info is stripped (the clone has no distinct
/// source location). Reruns are idempotent: self calls are reset to the base
/// symbol before re-deciding, and existing clones are found by the marker.
///
//===----------------------------------------------------------------------===//

#include "Reussir/IR/ReussirDialect.h"
#include "Reussir/IR/ReussirOps.h"
#include "Reussir/IR/ReussirTypes.h"
#include "Reussir/Transformation/Passes.h"
#include "Reussir/Transformation/SpecialPointerTag.h"
#include "Reussir/Transformation/Specialization.h"

#include <llvm/ADT/DenseMap.h>
#include <llvm/ADT/DenseSet.h>
#include <llvm/ADT/StringSet.h>
#include <mlir/Dialect/Func/IR/FuncOps.h>
#include <mlir/Dialect/LLVMIR/LLVMDialect.h>
#include <mlir/Dialect/SCF/IR/SCF.h>
#include <mlir/Dialect/UB/IR/UBOps.h>
#include <mlir/IR/Location.h>
#include <mlir/IR/SymbolTable.h>
#include <mlir/Interfaces/ControlFlowInterfaces.h>
#include <mlir/Pass/Pass.h>

#include <map>
#include <optional>
#include <string>

namespace reussir {

#define GEN_PASS_DEF_REUSSIRUNIQUECARRYINGRECURSIONANALYSISPASS
#include "Reussir/Transformation/Passes.h.inc"

namespace {

static constexpr llvm::StringLiteral kCarryingUniquenessAttr =
    "reussir.carrying_uniqueness";
static constexpr llvm::StringLiteral kUniqueCloneAttr = "reussir.unique_clone";
// Marks the `rc.assume_unique` ops that assert loop state members, so that a
// rerun of the pass can remove them before it decides again.
static constexpr llvm::StringLiteral kLoopCarriedAttr = "reussir.loop_carried";

struct UniqueCarryingValue {
  bool unknown = false;
  llvm::BitVector carriedArgs;
  bool fresh = false;

  // No contributing path (yet): the identity of the join.
  static UniqueCarryingValue getBottom() { return {}; }

  // Unknown provenance: absorbing, never unique.
  static UniqueCarryingValue getUnknown() {
    UniqueCarryingValue value;
    value.unknown = true;
    return value;
  }

  static UniqueCarryingValue getArgument(unsigned index) {
    UniqueCarryingValue value;
    value.unknown = false;
    value.carriedArgs.resize(index + 1);
    value.carriedArgs.set(index);
    return value;
  }

  static UniqueCarryingValue getFresh() {
    UniqueCarryingValue value;
    value.unknown = false;
    value.fresh = true;
    return value;
  }

  bool operator==(const UniqueCarryingValue &rhs) const {
    return unknown == rhs.unknown && fresh == rhs.fresh &&
           carriedArgs == rhs.carriedArgs;
  }

  static UniqueCarryingValue join(const UniqueCarryingValue &lhs,
                                  const UniqueCarryingValue &rhs) {
    if (lhs.unknown || rhs.unknown)
      return getUnknown();

    UniqueCarryingValue joined;
    joined.unknown = false;
    joined.fresh = lhs.fresh || rhs.fresh;
    joined.carriedArgs.resize(
        std::max(lhs.carriedArgs.size(), rhs.carriedArgs.size()));
    joined.carriedArgs |= lhs.carriedArgs;
    joined.carriedArgs |= rhs.carriedArgs;
    return joined;
  }

  bool isCarrying() const { return !unknown && (fresh || carriedArgs.any()); }

  bool isProvenUniqueUnder(const llvm::BitVector &assumedArgs) const {
    if (!isCarrying())
      return false;
    for (int bit = carriedArgs.find_first(); bit >= 0;
         bit = carriedArgs.find_next(bit)) {
      if (static_cast<unsigned>(bit) >= assumedArgs.size() ||
          !assumedArgs.test(bit))
        return false;
    }
    return true;
  }

  void print(llvm::raw_ostream &os) const {
    if (unknown) {
      os << "Unknown";
      return;
    }
    if (!fresh && carriedArgs.none()) {
      os << "Bottom";
      return;
    }
    os << "{fresh=" << (fresh ? "true" : "false") << ", args=[";
    bool first = true;
    for (int bit = carriedArgs.find_first(); bit >= 0;
         bit = carriedArgs.find_next(bit)) {
      if (!first)
        os << ", ";
      os << bit;
      first = false;
    }
    os << "]}";
  }
};

static bool isRcType(mlir::Type type) { return llvm::isa<RcType>(type); }

static bool isAssumableRcType(mlir::Type type) {
  auto rcType = llvm::dyn_cast<RcType>(type);
  return rcType && !rcType.isRegional();
}

static bool hasRcResults(mlir::TypeRange types) {
  return llvm::any_of(types, isRcType);
}

static bool isCoveredBy(const llvm::BitVector &bits,
                        const llvm::BitVector &assumed) {
  for (int bit = bits.find_first(); bit >= 0; bit = bits.find_next(bit))
    if (static_cast<unsigned>(bit) >= assumed.size() || !assumed.test(bit))
      return false;
  return true;
}

static bool hasBitFrom(const llvm::BitVector &bits, unsigned first) {
  for (int bit = bits.find_first(); bit >= 0; bit = bits.find_next(bit))
    if (static_cast<unsigned>(bit) >= first)
      return true;
  return false;
}

// Unique under `assumed`, or never a shared heap cell (bottom).
static bool isUniqueOrImmediateUnder(const UniqueCarryingValue &value,
                                     const llvm::BitVector &assumed) {
  return !value.unknown && isCoveredBy(value.carriedArgs, assumed);
}

// Whether `user` can run more than once each time the code in `home` runs.
static bool repeatsBelow(mlir::Operation *user, mlir::Region *home) {
  mlir::Region *repetitive = mlir::getEnclosingRepetitiveRegion(user);
  return repetitive && !repetitive->isAncestor(home);
}

using FieldPath = llvm::SmallVector<int64_t, 4>;

// A state member of an `scf.while` as seen from `root`: a block argument of
// one of its regions, or one of its results. `fields` leads from `root` to
// the counted member through `[value]` records.
struct MemberRef {
  mlir::Value root;
  FieldPath fields;
};

// A state member of a loop: the state operand and the fields inside it.
// `types` holds the result types of the extracts that read it, when a region
// of the loop reads it.
struct StateMember {
  unsigned operand;
  FieldPath fields;
  llvm::SmallVector<mlir::Type> types;
};

static std::string memberKey(unsigned operand, llvm::ArrayRef<int64_t> fields) {
  std::string key = std::to_string(operand);
  for (int64_t field : fields) {
    key += '/';
    key += std::to_string(field);
  }
  return key;
}

// The loop whose state `root` holds, and the state operand.
static mlir::scf::WhileOp getStateLoop(mlir::Value root, unsigned &operand) {
  if (auto arg = llvm::dyn_cast<mlir::BlockArgument>(root)) {
    auto loop = llvm::dyn_cast_or_null<mlir::scf::WhileOp>(
        arg.getOwner()->getParentOp());
    if (!loop || !arg.getOwner()->isEntryBlock())
      return {};
    operand = arg.getArgNumber();
    return loop;
  }
  auto result = llvm::cast<mlir::OpResult>(root);
  auto loop = llvm::dyn_cast<mlir::scf::WhileOp>(result.getOwner());
  if (loop)
    operand = result.getResultNumber();
  return loop;
}

// Follows `reussir.record.extract` from `value` back to loop state.
static std::optional<MemberRef> traceToState(mlir::Value value) {
  FieldPath reversed;
  while (auto extract = value.getDefiningOp<ReussirRecordExtractOp>()) {
    reversed.push_back(extract.getIndex().getZExtValue());
    value = extract.getRecord();
  }
  unsigned operand;
  if (!getStateLoop(value, operand))
    return std::nullopt;
  return MemberRef{value, FieldPath(llvm::reverse(reversed))};
}

// Whether the member at `ref` has at most one consumer, counted over all
// extracts of it. See the loop rules in the file header.
static bool hasExclusiveUses(const MemberRef &ref) {
  mlir::Value root = ref.root;
  mlir::Region *home = root.getParentRegion();
  unsigned consumers = 0;
  llvm::SmallVector<std::pair<mlir::Value, size_t>> worklist{{ref.root, 0}};
  while (!worklist.empty()) {
    auto [value, depth] = worklist.pop_back_val();
    for (mlir::Operation *user : value.getUsers()) {
      if (depth == ref.fields.size()) {
        if (isUnsafeRcOperation(user))
          return false;
        if (llvm::isa<ReussirRcIncOp, ReussirRcDecOp, ReussirRcBorrowOp,
                      ReussirRcFetchOp, ReussirRcIsUniqueOp,
                      ReussirRcAssumeUniqueOp>(user))
          continue;
      } else if (auto extract = llvm::dyn_cast<ReussirRecordExtractOp>(user)) {
        if (static_cast<int64_t>(extract.getIndex().getZExtValue()) ==
            ref.fields[depth])
          worklist.push_back({extract.getField(), depth + 1});
        continue;
      } else if (auto spilled = llvm::dyn_cast<ReussirRefSpilledOp>(user)) {
        if (!llvm::all_of(spilled->getUsers(), [](mlir::Operation *drop) {
              return llvm::isa<ReussirRefDropOp>(drop);
            }))
          return false;
        continue;
      }
      if (repeatsBelow(user, home) || ++consumers > 1)
        return false;
    }
  }
  return true;
}

// The counted members of the state of `loop` that one of its regions reads.
static llvm::SmallVector<StateMember>
collectStateMembers(mlir::scf::WhileOp loop) {
  llvm::SmallVector<StateMember> members;
  llvm::StringSet<> seen;
  auto add = [&](unsigned operand, const FieldPath &fields,
                 llvm::ArrayRef<mlir::Type> types) {
    if (seen.insert(memberKey(operand, fields)).second)
      members.push_back({operand, fields, llvm::to_vector(types)});
  };
  for (mlir::Region *region : {&loop.getBefore(), &loop.getAfter()}) {
    for (mlir::BlockArgument arg : region->front().getArguments()) {
      if (isAssumableRcType(arg.getType())) {
        add(arg.getArgNumber(), {}, {});
        continue;
      }
      struct Pending {
        mlir::Value value;
        FieldPath fields;
        llvm::SmallVector<mlir::Type> types;
      };
      llvm::SmallVector<Pending> worklist{{arg, {}, {}}};
      while (!worklist.empty()) {
        Pending pending = worklist.pop_back_val();
        for (mlir::Operation *user : pending.value.getUsers()) {
          auto extract = llvm::dyn_cast<ReussirRecordExtractOp>(user);
          if (!extract)
            continue;
          Pending next = pending;
          next.value = extract.getField();
          next.fields.push_back(extract.getIndex().getZExtValue());
          next.types.push_back(next.value.getType());
          if (isAssumableRcType(next.value.getType()))
            add(arg.getArgNumber(), next.fields, next.types);
          else if (llvm::isa<RecordType>(next.value.getType()))
            worklist.push_back(std::move(next));
        }
      }
    }
  }
  return members;
}

using FunctionSummaryMap =
    llvm::StringMap<llvm::SmallVector<UniqueCarryingValue>>;
using SpecializationEntry = std::pair<std::string, llvm::BitVector>;
using SpecializationMap = llvm::SmallVector<SpecializationEntry>;
using SpecializationNameEntry = std::pair<std::string, std::string>;
using SpecializationNameMap = llvm::SmallVector<SpecializationNameEntry>;
using SpecializationCloneEntry = std::pair<std::string, mlir::func::FuncOp>;
using SpecializationCloneMap = llvm::SmallVector<SpecializationCloneEntry>;

template <typename ValueT>
static ValueT *findSpecializationValue(
    llvm::SmallVectorImpl<std::pair<std::string, ValueT>> &entries,
    llvm::StringRef key) {
  for (auto &entry : entries)
    if (entry.first == key)
      return &entry.second;
  return nullptr;
}

template <typename ValueT>
static const ValueT *findSpecializationValue(
    const llvm::SmallVectorImpl<std::pair<std::string, ValueT>> &entries,
    llvm::StringRef key) {
  for (const auto &entry : entries)
    if (entry.first == key)
      return &entry.second;
  return nullptr;
}

class ProvenanceEvaluator {
public:
  explicit ProvenanceEvaluator(const FunctionSummaryMap &summaries)
      : summaries(summaries) {}

  UniqueCarryingValue evaluate(mlir::Value value) {
    if (!isRcType(value.getType()))
      return UniqueCarryingValue::getUnknown();
    if (auto it = cache.find(value); it != cache.end())
      return it->second;
    if (!active.insert(value).second)
      return UniqueCarryingValue::getUnknown();

    // Loop state members count their uses over all extracts, so the sharing
    // check below does not apply to them.
    if (std::optional<MemberRef> member = traceToState(value)) {
      UniqueCarryingValue result = evaluateStateMember(*member);
      active.erase(value);
      cache[value] = result;
      return result;
    }

    UniqueCarryingValue result = UniqueCarryingValue::getUnknown();
    if (auto blockArg = llvm::dyn_cast<mlir::BlockArgument>(value)) {
      auto *owner = blockArg.getOwner();
      // A borrowed argument carries nothing: its caller still holds it, so
      // it is never unique here whatever the caller passed.
      if (owner && owner->isEntryBlock()) {
        if (llvm::isa<mlir::func::FuncOp>(owner->getParentOp()) &&
            !isBorrowedArgument(blockArg))
          result = UniqueCarryingValue::getArgument(blockArg.getArgNumber());
      }
    } else if (mlir::Operation *def = value.getDefiningOp()) {
      result = evaluateResult(
          def, llvm::cast<mlir::OpResult>(value).getResultNumber());
    }

    // Provenance does not survive sharing: a value retained elsewhere (an
    // `rc.inc` alias) or consumed more than once reaches its consumer with
    // count > 1 no matter how it was produced. See the sharing-discipline
    // note in the file header.
    if (result.isCarrying() && isSharedAfterDefinition(value))
      result = UniqueCarryingValue::getUnknown();

    active.erase(value);
    cache[value] = result;
    return result;
  }

  // Whether `value`'s uses can elevate its count on some path before its
  // consumer runs. Forwarding terminators and read-only observers are
  // harmless; an explicit retain always disqualifies; any second consuming
  // user does too (conservatively, even on a mutually exclusive path).
  static bool isSharedAfterDefinition(mlir::Value value) {
    unsigned consumingUses = 0;
    for (mlir::Operation *user : value.getUsers()) {
      if (isUnsafeRcOperation(user) || llvm::isa<ReussirRcIncOp>(user))
        return true;
      if (llvm::isa<ReussirRcBorrowOp, ReussirRcFetchOp, ReussirRcIsUniqueOp,
                    ReussirRcAssumeUniqueOp>(user))
        continue;
      // A use in a loop below the definition can run more than once.
      if (repeatsBelow(user, value.getParentRegion()))
        return true;
      if (llvm::isa<mlir::scf::YieldOp, ReussirScfYieldOp,
                    mlir::func::ReturnOp>(user))
        continue;
      if (++consumingUses > 1)
        return true;
    }
    return false;
  }

  // The members of `candidates` in the largest set S of the loop rules (see
  // the file header). `initIsUnique` decides the rule for initial values;
  // `assumed` holds the bits proven before the loop.
  llvm::SmallVector<StateMember> provenStateMembers(
      mlir::scf::WhileOp loop, llvm::ArrayRef<StateMember> candidates,
      llvm::function_ref<bool(const UniqueCarryingValue &)> initIsUnique,
      const llvm::BitVector &assumed) {
    mlir::Block &before = loop.getBefore().front();
    mlir::scf::ConditionOp condition = loop.getConditionOp();
    llvm::SmallVector<StateMember> members;
    for (const StateMember &member : candidates) {
      if (member.operand >= before.getNumArguments())
        continue;
      mlir::BlockArgument arg = before.getArgument(member.operand);
      if (condition.getArgs()[member.operand] != arg ||
          !hasExclusiveUses({arg, member.fields}) ||
          !memberBit(loop, member.operand, member.fields) ||
          !initIsUnique(
              evaluateField(loop.getInits()[member.operand], member.fields)))
        continue;
      members.push_back(member);
    }
    mlir::scf::YieldOp yield = loop.getYieldOp();
    while (true) {
      llvm::BitVector allowed = assumed;
      for (const StateMember &member : members) {
        unsigned bit = *memberBit(loop, member.operand, member.fields);
        allowed.resize(std::max<unsigned>(allowed.size(), bit + 1));
        allowed.set(bit);
      }
      size_t before = members.size();
      llvm::erase_if(members, [&](const StateMember &member) {
        return !isUniqueOrImmediateUnder(
            evaluateField(yield.getResults()[member.operand], member.fields),
            allowed);
      });
      if (members.size() == before)
        return members;
    }
  }

  std::optional<unsigned> memberBit(mlir::scf::WhileOp loop, unsigned operand,
                                    llvm::ArrayRef<int64_t> fields) {
    auto funcOp = loop->getParentOfType<mlir::func::FuncOp>();
    if (!funcOp)
      return std::nullopt;
    auto [it, inserted] =
        memberBits[loop].try_emplace(memberKey(operand, fields), 0);
    if (inserted)
      it->second = funcOp.getNumArguments() + nextMemberBit[funcOp]++;
    return it->second;
  }

private:
  // The provenance of the member at `fields` inside the record `value`.
  UniqueCarryingValue evaluateField(mlir::Value value,
                                    llvm::ArrayRef<int64_t> fields) {
    if (fields.empty())
      return evaluate(value);
    if (std::optional<MemberRef> member = traceToState(value)) {
      member->fields.append(fields.begin(), fields.end());
      return evaluateStateMember(*member);
    }
    // A record value that more than one use can read would share its
    // members.
    mlir::Operation *def = value.getDefiningOp();
    if (!def || !value.hasOneUse() ||
        repeatsBelow(*value.getUsers().begin(), value.getParentRegion()))
      return UniqueCarryingValue::getUnknown();
    if (auto compound = llvm::dyn_cast<ReussirRecordCompoundOp>(def)) {
      if (static_cast<size_t>(fields.front()) >= compound.getFields().size())
        return UniqueCarryingValue::getUnknown();
      return evaluateField(compound.getFields()[fields.front()],
                           fields.drop_front());
    }
    if (auto extract = llvm::dyn_cast<ReussirRecordExtractOp>(def)) {
      FieldPath outer{static_cast<int64_t>(extract.getIndex().getZExtValue())};
      outer.append(fields.begin(), fields.end());
      return evaluateField(extract.getRecord(), outer);
    }
    unsigned resultIndex = llvm::cast<mlir::OpResult>(value).getResultNumber();
    if (llvm::isa<ReussirRecordDispatchOp>(def))
      return joinRegionYieldFields<ReussirScfYieldOp>(def, resultIndex, fields);
    if (llvm::isa<mlir::scf::IfOp, mlir::scf::IndexSwitchOp,
                  mlir::scf::ExecuteRegionOp>(def))
      return joinRegionYieldFields<mlir::scf::YieldOp>(def, resultIndex,
                                                       fields);
    return UniqueCarryingValue::getUnknown();
  }

  template <typename YieldOpT>
  UniqueCarryingValue joinRegionYieldFields(mlir::Operation *op,
                                            unsigned resultIndex,
                                            llvm::ArrayRef<int64_t> fields) {
    UniqueCarryingValue joined = UniqueCarryingValue::getBottom();
    for (mlir::Region &region : op->getRegions()) {
      if (region.empty())
        continue;
      auto yieldOp = llvm::dyn_cast<YieldOpT>(region.front().getTerminator());
      if (!yieldOp || resultIndex >= yieldOp->getNumOperands())
        return UniqueCarryingValue::getUnknown();
      joined = UniqueCarryingValue::join(
          joined, evaluateField(yieldOp->getOperand(resultIndex), fields));
    }
    return joined;
  }

  // A member read from a region argument is its bit. A member read from a
  // loop result is unique when the initial values of the proven members
  // are.
  UniqueCarryingValue evaluateStateMember(const MemberRef &ref) {
    unsigned operand;
    mlir::scf::WhileOp loop = getStateLoop(ref.root, operand);
    if (!hasExclusiveUses(ref))
      return UniqueCarryingValue::getUnknown();
    if (llvm::isa<mlir::BlockArgument>(ref.root)) {
      std::optional<unsigned> bit = memberBit(loop, operand, ref.fields);
      return bit ? UniqueCarryingValue::getArgument(*bit)
                 : UniqueCarryingValue::getUnknown();
    }
    auto key =
        std::make_pair(loop.getOperation(), memberKey(operand, ref.fields));
    if (auto it = loopResults.find(key); it != loopResults.end())
      return it->second;
    loopResults[key] = UniqueCarryingValue::getUnknown();

    llvm::SmallVector<StateMember> candidates = collectStateMembers(loop);
    std::string wanted = memberKey(operand, ref.fields);
    if (llvm::none_of(candidates, [&](const StateMember &member) {
          return memberKey(member.operand, member.fields) == wanted;
        }))
      candidates.push_back({operand, ref.fields, {}});
    llvm::SmallVector<StateMember> proven = provenStateMembers(
        loop, candidates,
        [](const UniqueCarryingValue &init) { return !init.unknown; }, {});
    UniqueCarryingValue result = UniqueCarryingValue::getUnknown();
    if (llvm::any_of(proven, [&](const StateMember &member) {
          return memberKey(member.operand, member.fields) == wanted;
        })) {
      result = UniqueCarryingValue::getFresh();
      for (const StateMember &member : proven)
        result = UniqueCarryingValue::join(
            result,
            evaluateField(loop.getInits()[member.operand], member.fields));
    }
    loopResults[key] = result;
    return result;
  }

  UniqueCarryingValue evaluateResult(mlir::Operation *op,
                                     unsigned resultIndex) {
    // Values that are never a live heap cell another reference can see
    // contribute nothing (bottom): the poison of an unreachable arm (after
    // a panic; it is never produced) and a nullary constructor's tagged
    // immediate when the special-pointer-tag scheme is on for its type
    // (`rc.assume_unique` then drops its assumption for immediates). As
    // `Unknown` they would absorb the join and block sound specializations.
    if (llvm::isa<mlir::ub::PoisonOp>(op))
      return UniqueCarryingValue::getBottom();
    if (auto tagged = llvm::dyn_cast<ReussirRcTaggedOp>(op)) {
      auto module = op->getParentOfType<mlir::ModuleOp>();
      bool immediates = module && module->hasAttr(kSpecialPtrTagAttr) &&
                        tagged.getRcPtr().getType().mayCarrySpecialPointerTag();
      return immediates ? UniqueCarryingValue::getBottom()
                        : UniqueCarryingValue::getUnknown();
    }
    // A create initializes its count to 1 — unless `skip_rc` elides that
    // initialization (reuse/TRMC machinery), in which case the box keeps
    // whatever count it already had.
    if (auto create = llvm::dyn_cast<ReussirRcCreateOp>(op))
      return create.getSkipRc() ? UniqueCarryingValue::getUnknown()
                                : UniqueCarryingValue::getFresh();
    if (auto create = llvm::dyn_cast<ReussirArrayInstantiateOp>(op))
      return create.getSkipRc() ? UniqueCarryingValue::getUnknown()
                                : UniqueCarryingValue::getFresh();
    if (llvm::isa<ReussirArrayCreateOp>(op))
      return UniqueCarryingValue::getFresh();
    if (auto create = llvm::dyn_cast<ReussirRcCreateCompoundOp>(op))
      return create.getSkipRc() ? UniqueCarryingValue::getUnknown()
                                : UniqueCarryingValue::getFresh();
    if (auto create = llvm::dyn_cast<ReussirRcCreateVariantOp>(op))
      return create.getSkipRc() ? UniqueCarryingValue::getUnknown()
                                : UniqueCarryingValue::getFresh();

    if (auto callOp = llvm::dyn_cast<mlir::func::CallOp>(op)) {
      auto it = summaries.find(callOp.getCallee());
      if (it == summaries.end() || resultIndex >= it->second.size())
        return UniqueCarryingValue::getUnknown();
      const UniqueCarryingValue &summary = it->second[resultIndex];
      if (summary.unknown)
        return summary;
      UniqueCarryingValue mapped = UniqueCarryingValue::getBottom();
      mapped.fresh = summary.fresh;
      for (int argIndex = summary.carriedArgs.find_first(); argIndex >= 0;
           argIndex = summary.carriedArgs.find_next(argIndex)) {
        if (static_cast<unsigned>(argIndex) >= callOp.getNumOperands())
          continue;
        mapped = UniqueCarryingValue::join(
            mapped, evaluate(callOp.getOperand(argIndex)));
      }
      return mapped;
    }

    if (auto withUniqueView =
            llvm::dyn_cast<ReussirArrayWithUniqueViewOp>(op)) {
      auto yieldOp = llvm::dyn_cast<ReussirScfYieldOp>(
          withUniqueView.getBody().front().getTerminator());
      if (!yieldOp)
        return UniqueCarryingValue::getUnknown();
      // The implicit-result form (an empty yield) returns the uniquified
      // array itself: count 1 by the op's contract. An explicit yield is an
      // ordinary forward — same-typed or not, it need not be the array.
      if (withUniqueView.getResult() && yieldOp.getNumOperands() == 0)
        return UniqueCarryingValue::getFresh();
      if (resultIndex >= yieldOp.getNumOperands())
        return UniqueCarryingValue::getUnknown();
      return evaluate(yieldOp.getOperand(resultIndex));
    }

    if (auto extract = llvm::dyn_cast<ReussirRecordExtractOp>(op))
      return evaluateField(
          extract.getRecord(),
          {static_cast<int64_t>(extract.getIndex().getZExtValue())});

    // A variant dispatch's results are exhaustively defined by its arms'
    // yields — the dominant control-flow shape of frontend-emitted code
    // (every `match`).
    if (llvm::isa<ReussirRecordDispatchOp>(op))
      return joinRegionYields<ReussirScfYieldOp>(op, resultIndex);

    // Only structured ops whose results come *exclusively* from region
    // yields may be traced this way. Loop ops are excluded on purpose:
    // `scf.for`/`scf.while` results can be the init operands (a zero-trip
    // loop), a path a yield-only join would silently miss.
    if (llvm::isa<mlir::scf::IfOp, mlir::scf::IndexSwitchOp,
                  mlir::scf::ExecuteRegionOp>(op))
      return joinRegionYields<mlir::scf::YieldOp>(op, resultIndex);

    return UniqueCarryingValue::getUnknown();
  }

  template <typename YieldOpT>
  UniqueCarryingValue joinRegionYields(mlir::Operation *op,
                                       unsigned resultIndex) {
    return joinRegionYieldFields<YieldOpT>(op, resultIndex, {});
  }

  const FunctionSummaryMap &summaries;
  llvm::DenseMap<mlir::Value, UniqueCarryingValue> cache;
  llvm::SmallDenseSet<mlir::Value, 16> active;
  llvm::DenseMap<mlir::Operation *, llvm::StringMap<unsigned>> memberBits;
  llvm::DenseMap<mlir::Operation *, unsigned> nextMemberBit;
  std::map<std::pair<mlir::Operation *, std::string>, UniqueCarryingValue>
      loopResults;
};

static void setCarryingUniquenessAttr(mlir::Operation *op, bool enabled) {
  if (enabled)
    op->setAttr(kCarryingUniquenessAttr, mlir::UnitAttr::get(op->getContext()));
  else
    op->removeAttr(kCarryingUniquenessAttr);
}

static bool areAllRcValuesCarrying(mlir::ValueRange values,
                                   ProvenanceEvaluator &evaluator) {
  bool foundRcValue = false;
  for (mlir::Value value : values) {
    if (!isRcType(value.getType()))
      continue;
    foundRcValue = true;
    if (!evaluator.evaluate(value).isCarrying())
      return false;
  }
  return foundRcValue;
}

static bool areEqualSummaries(const FunctionSummaryMap &lhs,
                              const FunctionSummaryMap &rhs) {
  if (lhs.size() != rhs.size())
    return false;
  for (const auto &entry : lhs) {
    auto rhsIt = rhs.find(entry.getKey());
    if (rhsIt == rhs.end() || rhsIt->second != entry.getValue())
      return false;
  }
  return true;
}

// The start of the fixpoint: bottom for a function with a body (optimism
// about recursion), `Unknown` for a declaration, whose results may be
// anything.
static llvm::SmallVector<UniqueCarryingValue>
initialFunctionSummary(mlir::func::FuncOp funcOp) {
  return llvm::SmallVector<UniqueCarryingValue>(
      funcOp.getNumResults(), funcOp.isDeclaration()
                                  ? UniqueCarryingValue::getUnknown()
                                  : UniqueCarryingValue::getBottom());
}

static llvm::SmallVector<UniqueCarryingValue>
computeFunctionSummary(mlir::func::FuncOp funcOp,
                       const FunctionSummaryMap &summaries) {
  if (funcOp.isDeclaration())
    return initialFunctionSummary(funcOp);
  ProvenanceEvaluator evaluator(summaries);
  llvm::SmallVector<UniqueCarryingValue> summary =
      initialFunctionSummary(funcOp);
  funcOp.walk([&](mlir::func::ReturnOp returnOp) {
    for (auto [index, operand] : llvm::enumerate(returnOp.getOperands())) {
      if (!isRcType(operand.getType()))
        continue;
      UniqueCarryingValue value = evaluator.evaluate(operand);
      // Only argument bits may leave the function.
      if (hasBitFrom(value.carriedArgs, funcOp.getNumArguments()))
        value = UniqueCarryingValue::getUnknown();
      summary[index] = UniqueCarryingValue::join(summary[index], value);
    }
  });
  return summary;
}

static bool isCarryingUniquenessRegionOp(mlir::Operation *op,
                                         const FunctionSummaryMap &summaries) {
  auto *dialect = op->getDialect();
  bool supportedOp = (dialect && dialect->getNamespace() == "scf") ||
                     llvm::isa<ReussirArrayWithUniqueViewOp>(op);
  if (!supportedOp || !hasRcResults(op->getResultTypes()))
    return false;
  ProvenanceEvaluator evaluator(summaries);
  return areAllRcValuesCarrying(op->getResults(), evaluator);
}

static bool isCarryingUniquenessFunction(mlir::func::FuncOp funcOp,
                                         const FunctionSummaryMap &summaries) {
  auto it = summaries.find(funcOp.getName());
  if (it == summaries.end() || funcOp.isDeclaration() ||
      !hasRcResults(funcOp.getResultTypes()))
    return false;
  for (auto [index, type] : llvm::enumerate(funcOp.getResultTypes())) {
    if (!isRcType(type))
      continue;
    if (index >= it->second.size() || !it->second[index].isCarrying())
      return false;
  }
  return true;
}

static bool hasSelfRecursiveCall(mlir::func::FuncOp funcOp) {
  bool found = false;
  llvm::StringRef name = funcOp.getName();
  funcOp.walk([&](mlir::func::CallOp callOp) {
    if (callOp.getCallee() == name)
      found = true;
  });
  return found;
}

// A clone is recognized by its marker attribute; the name check is a
// belt-and-suspenders fallback for IR that predates the marker.
static bool isUniqueClone(mlir::func::FuncOp funcOp) {
  return funcOp->hasAttr(kUniqueCloneAttr) ||
         funcOp.getName().contains(".unique");
}

static bool isUniqueCloneOf(llvm::StringRef baseName, llvm::StringRef callee) {
  if (callee == baseName)
    return true;
  return callee.starts_with((baseName + ".unique").str());
}

static void resetDirectSelfCallsToBase(mlir::func::FuncOp funcOp,
                                       llvm::StringRef baseName) {
  funcOp.walk([&](mlir::func::CallOp callOp) {
    if (isUniqueCloneOf(baseName, callOp.getCallee()))
      callOp.setCallee(baseName);
  });
}

static llvm::BitVector
collectCarriedRcArguments(mlir::func::FuncOp funcOp,
                          const FunctionSummaryMap &summaries) {
  llvm::BitVector carriedArgs(funcOp.getNumArguments());
  auto it = summaries.find(funcOp.getName());
  if (it == summaries.end())
    return carriedArgs;
  for (const UniqueCarryingValue &value : it->second) {
    if (value.unknown)
      continue;
    carriedArgs.resize(std::max(carriedArgs.size(), value.carriedArgs.size()));
    carriedArgs |= value.carriedArgs;
  }
  for (unsigned i = 0; i < funcOp.getNumArguments(); ++i)
    if (!isAssumableRcType(funcOp.getArgument(i).getType()))
      carriedArgs.reset(i);
  return carriedArgs;
}

static void insertAssumeUniqueAtEntry(mlir::func::FuncOp funcOp,
                                      const llvm::BitVector &carriedArgs) {
  if (funcOp.empty())
    return;

  mlir::OpBuilder builder(funcOp.getContext());
  builder.setInsertionPointToStart(&funcOp.getBody().front());
  for (int index = carriedArgs.find_first(); index >= 0;
       index = carriedArgs.find_next(index)) {
    if (static_cast<unsigned>(index) >= funcOp.getNumArguments())
      continue;
    mlir::BlockArgument arg = funcOp.getArgument(index);
    if (!isAssumableRcType(arg.getType()))
      continue;
    ReussirRcAssumeUniqueOp::create(builder, funcOp.getLoc(), arg);
  }
}

static std::string encodeSpecializationKey(const llvm::BitVector &carriedArgs) {
  std::string key;
  llvm::raw_string_ostream os(key);
  bool first = true;
  for (int bit = carriedArgs.find_first(); bit >= 0;
       bit = carriedArgs.find_next(bit)) {
    if (!first)
      os << '_';
    os << bit;
    first = false;
  }
  return key;
}

static llvm::BitVector computeUniqueCallArguments(
    mlir::func::CallOp callOp, ProvenanceEvaluator &evaluator,
    const llvm::BitVector &assumedArgs, const llvm::BitVector &candidateArgs) {
  llvm::BitVector provenArgs(candidateArgs.size());
  for (int argIndex = candidateArgs.find_first(); argIndex >= 0;
       argIndex = candidateArgs.find_next(argIndex)) {
    if (static_cast<unsigned>(argIndex) >= callOp.getNumOperands())
      continue;
    if (evaluator.evaluate(callOp.getOperand(argIndex))
            .isProvenUniqueUnder(assumedArgs))
      provenArgs.set(argIndex);
  }
  return provenArgs;
}

static SpecializationMap
collectUniqueSpecializations(mlir::func::FuncOp funcOp,
                             const FunctionSummaryMap &summaries,
                             const llvm::BitVector &candidateArgs) {
  SpecializationMap specializations;
  llvm::SmallVector<llvm::BitVector> worklist;

  auto enqueue = [&](const llvm::BitVector &assumedArgs) {
    if (!assumedArgs.any())
      return;
    std::string key = encodeSpecializationKey(assumedArgs);
    if (findSpecializationValue(specializations, key))
      return;
    specializations.push_back({std::move(key), assumedArgs});
    worklist.push_back(assumedArgs);
  };

  auto collectFromAssumedArgs = [&](const llvm::BitVector &assumedArgs) {
    ProvenanceEvaluator evaluator(summaries);
    funcOp.walk([&](mlir::func::CallOp callOp) {
      if (callOp.getCallee() != funcOp.getName())
        return;
      enqueue(computeUniqueCallArguments(callOp, evaluator, assumedArgs,
                                         candidateArgs));
    });
  };

  llvm::BitVector emptyAssumptions(candidateArgs.size());
  collectFromAssumedArgs(emptyAssumptions);
  while (!worklist.empty())
    collectFromAssumedArgs(worklist.pop_back_val());
  return specializations;
}

static SpecializationNameMap
buildSpecializationNames(llvm::StringRef baseName,
                         const SpecializationMap &specializations) {
  SpecializationNameMap names;
  bool usePlainUniqueName = specializations.size() == 1;
  for (const auto &entry : specializations) {
    std::string cloneName = usePlainUniqueName
                                ? (baseName + ".unique").str()
                                : (baseName + ".unique_" + entry.first).str();
    names.push_back({entry.first, std::move(cloneName)});
  }
  return names;
}

static mlir::func::FuncOp getOrCreateUniqueClone(
    mlir::func::FuncOp funcOp, mlir::SymbolTable &symbolTable,
    llvm::StringRef uniqueName, const llvm::BitVector &carriedArgs) {
  if (auto existing = symbolTable.lookup<mlir::func::FuncOp>(uniqueName))
    return existing;

  auto uniqueFunc = clonePrivateSpecialization(funcOp, uniqueName, symbolTable);
  uniqueFunc->setAttr(kUniqueCloneAttr,
                      mlir::UnitAttr::get(funcOp.getContext()));

  insertAssumeUniqueAtEntry(uniqueFunc, carriedArgs);
  return uniqueFunc;
}

static void rewriteSelfCallsForSpecialization(
    mlir::func::FuncOp funcOp, llvm::StringRef baseName,
    const FunctionSummaryMap &summaries, const llvm::BitVector &assumedArgs,
    const llvm::BitVector &candidateArgs,
    const SpecializationNameMap &specializationNames) {
  ProvenanceEvaluator evaluator(summaries);
  funcOp.walk([&](mlir::func::CallOp callOp) {
    if (callOp.getCallee() != baseName)
      return;
    llvm::BitVector targetArgs = computeUniqueCallArguments(
        callOp, evaluator, assumedArgs, candidateArgs);
    if (!targetArgs.any())
      return;
    const std::string *targetName = findSpecializationValue(
        specializationNames, encodeSpecializationKey(targetArgs));
    if (!targetName)
      return;
    callOp.setCallee(*targetName);
  });
}

// Removes the loop assertions of an earlier run, with the extracts that only
// they read.
static void removeLoopAssertions(mlir::ModuleOp moduleOp) {
  llvm::SmallVector<ReussirRcAssumeUniqueOp> assertions;
  moduleOp.walk([&](ReussirRcAssumeUniqueOp op) {
    if (op->hasAttr(kLoopCarriedAttr))
      assertions.push_back(op);
  });
  for (ReussirRcAssumeUniqueOp op : assertions) {
    mlir::Value value = op.getRcPtr();
    op.erase();
    while (auto extract = value.getDefiningOp<ReussirRecordExtractOp>()) {
      if (!extract->use_empty())
        break;
      value = extract.getRecord();
      extract.erase();
    }
  }
}

// Asserts at the start of both regions of each `scf.while` in `funcOp` the
// state members that are unique there. The assumptions in force are the
// arguments that the entry block asserts and the members of the enclosing
// loops.
static void assertLoopCarriedUniqueness(mlir::func::FuncOp funcOp,
                                        const FunctionSummaryMap &summaries) {
  if (funcOp.isDeclaration())
    return;
  ProvenanceEvaluator evaluator(summaries);
  mlir::Block &entry = funcOp.getBody().front();
  llvm::BitVector assumed(funcOp.getNumArguments());
  for (auto op : entry.getOps<ReussirRcAssumeUniqueOp>())
    if (auto arg = llvm::dyn_cast<mlir::BlockArgument>(op.getRcPtr());
        arg && arg.getOwner() == &entry)
      assumed.set(arg.getArgNumber());

  llvm::SmallVector<mlir::scf::WhileOp> loops;
  funcOp.walk<mlir::WalkOrder::PreOrder>(
      [&](mlir::scf::WhileOp loop) { loops.push_back(loop); });
  llvm::DenseMap<mlir::Operation *, llvm::BitVector> provenBits;
  for (mlir::scf::WhileOp loop : loops) {
    llvm::BitVector allowed = assumed;
    for (mlir::Operation *parent = loop->getParentOp(); parent != funcOp;
         parent = parent->getParentOp()) {
      auto it = provenBits.find(parent);
      if (it == provenBits.end())
        continue;
      allowed.resize(std::max(allowed.size(), it->second.size()));
      allowed |= it->second;
    }
    llvm::SmallVector<StateMember> proven = evaluator.provenStateMembers(
        loop, collectStateMembers(loop),
        [&](const UniqueCarryingValue &init) {
          return isUniqueOrImmediateUnder(init, allowed);
        },
        allowed);

    llvm::BitVector &bits = provenBits[loop];
    for (const StateMember &member : proven) {
      unsigned bit = *evaluator.memberBit(loop, member.operand, member.fields);
      bits.resize(std::max<unsigned>(bits.size(), bit + 1));
      bits.set(bit);
      // LLVM does not use an `llvm.assume` on the acquire load of an atomic
      // count, so the assertion only adds a load. The member stays proven
      // for loop results and for nested loops. Assert it again when a pass
      // uses the assumption in MLIR.
      mlir::Type memberType =
          member.types.empty()
              ? loop.getBefore().front().getArgument(member.operand).getType()
              : member.types.back();
      if (llvm::cast<RcType>(memberType).getAtomicKind() == AtomicKind::atomic)
        continue;
      for (mlir::Region *region : {&loop.getBefore(), &loop.getAfter()}) {
        mlir::OpBuilder builder =
            mlir::OpBuilder::atBlockBegin(&region->front());
        mlir::Value value = region->front().getArgument(member.operand);
        for (auto [field, type] : llvm::zip(member.fields, member.types))
          value = ReussirRecordExtractOp::create(
              builder, loop.getLoc(), type, value, builder.getIndexAttr(field));
        auto assertion =
            ReussirRcAssumeUniqueOp::create(builder, loop.getLoc(), value);
        assertion->setAttr(kLoopCarriedAttr, builder.getUnitAttr());
      }
    }
  }
}

struct UniqueCarryingRecursionAnalysisPass
    : public impl::ReussirUniqueCarryingRecursionAnalysisPassBase<
          UniqueCarryingRecursionAnalysisPass> {
  using Base::Base;

  void runOnOperation() override {
    auto moduleOp = getOperation();

    moduleOp.walk([&](mlir::Operation *op) {
      if (llvm::isa<mlir::func::FuncOp>(op) ||
          (op->getDialect() && op->getDialect()->getNamespace() == "scf"))
        op->removeAttr(kCarryingUniquenessAttr);
    });
    removeLoopAssertions(moduleOp);

    // Calls to a symbol outside this map (not a `func.func`) are Unknown.
    FunctionSummaryMap summaries;
    moduleOp.walk([&](mlir::func::FuncOp funcOp) {
      summaries[funcOp.getName()] = initialFunctionSummary(funcOp);
    });

    while (true) {
      FunctionSummaryMap nextSummaries;
      moduleOp.walk([&](mlir::func::FuncOp funcOp) {
        nextSummaries[funcOp.getName()] =
            computeFunctionSummary(funcOp, summaries);
      });

      if (areEqualSummaries(summaries, nextSummaries)) {
        summaries = std::move(nextSummaries);
        break;
      }
      summaries = std::move(nextSummaries);
    }

    moduleOp.walk([&](mlir::func::FuncOp funcOp) {
      setCarryingUniquenessAttr(
          funcOp, isCarryingUniquenessFunction(funcOp, summaries));
    });
    moduleOp.walk([&](mlir::Operation *op) {
      if (llvm::isa<mlir::func::FuncOp>(op))
        return;
      setCarryingUniquenessAttr(op,
                                isCarryingUniquenessRegionOp(op, summaries));
    });

    mlir::SymbolTable symbolTable(moduleOp);
    llvm::SmallVector<mlir::func::FuncOp> recursiveFunctions;
    moduleOp.walk([&](mlir::func::FuncOp funcOp) {
      if (!funcOp->hasAttr(kCarryingUniquenessAttr) || funcOp.isDeclaration() ||
          isUniqueClone(funcOp) || !hasSelfRecursiveCall(funcOp))
        return;
      if (!collectCarriedRcArguments(funcOp, summaries).any())
        return;
      recursiveFunctions.push_back(funcOp);
    });

    for (mlir::func::FuncOp funcOp : recursiveFunctions) {
      llvm::BitVector carriedArgs =
          collectCarriedRcArguments(funcOp, summaries);
      SpecializationMap specializations =
          collectUniqueSpecializations(funcOp, summaries, carriedArgs);
      if (specializations.empty())
        continue;

      SpecializationNameMap specializationNames =
          buildSpecializationNames(funcOp.getName(), specializations);
      SpecializationCloneMap clones;

      resetDirectSelfCallsToBase(funcOp, funcOp.getName());
      for (const auto &entry : specializations) {
        const std::string *cloneName =
            findSpecializationValue(specializationNames, entry.first);
        if (!cloneName)
          continue;
        clones.push_back(
            {entry.first, getOrCreateUniqueClone(funcOp, symbolTable,
                                                 *cloneName, entry.second)});
      }

      llvm::BitVector emptyAssumptions(funcOp.getNumArguments());
      rewriteSelfCallsForSpecialization(funcOp, funcOp.getName(), summaries,
                                        emptyAssumptions, carriedArgs,
                                        specializationNames);
      for (const auto &entry : specializations) {
        mlir::func::FuncOp *cloneFunc =
            findSpecializationValue(clones, entry.first);
        if (!cloneFunc)
          continue;
        resetDirectSelfCallsToBase(*cloneFunc, funcOp.getName());
        rewriteSelfCallsForSpecialization(*cloneFunc, funcOp.getName(),
                                          summaries, entry.second, carriedArgs,
                                          specializationNames);
      }
    }

    llvm::SmallVector<mlir::func::FuncOp> functions;
    moduleOp.walk(
        [&](mlir::func::FuncOp funcOp) { functions.push_back(funcOp); });
    for (mlir::func::FuncOp funcOp : functions)
      assertLoopCarriedUniqueness(funcOp, summaries);
  }
};

} // namespace
} // namespace reussir
