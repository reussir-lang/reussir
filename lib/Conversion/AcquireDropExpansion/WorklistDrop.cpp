//===----------------------------------------------------------------------===//
// Part of the Reussir Project, dual licensed under Apache License v2.0 or
// the MIT License. See
// https://github.com/reussir-lang/reussir/blob/main/LICENSE
// SPDX-License-Identifier: Apache-2.0 OR MIT
//===----------------------------------------------------------------------===//
#include "WorklistDrop.h"
#include "Reussir/Conversion/Blake3Symbol.h"
#include "Reussir/Transformation/SpecialPointerTag.h"
#include "TailDrop.h"
#include <format>
#include <llvm/ADT/TypeSwitch.h>
#include <llvm/Support/raw_ostream.h>
#include <llvm/TargetParser/Triple.h>
#include <mlir/Dialect/Arith/IR/Arith.h>
#include <mlir/Dialect/LLVMIR/LLVMDialect.h>
#include <mlir/Dialect/MemRef/IR/MemRef.h>
#include <mlir/Dialect/SCF/IR/SCF.h>
#include <string_view>

namespace reussir {
bool isForwardDrop(mlir::ModuleOp module) {
  auto order = module->getAttrOfType<mlir::StringAttr>("reussir.drop_order");
  return order && order.getValue() == "forward";
}
bool isInsideWorklistGlue(mlir::Operation *site) {
  auto function = site->getParentOfType<mlir::func::FuncOp>();
  return function && function->hasAttr(kWorklistGlueAttr);
}

namespace {
class WorklistGlue {
  mlir::ModuleOp module;
  mlir::PatternRewriter &builder;
  DropGlueSymbols *symbols;
  mlir::Location loc;
  bool tailRecursiveDrops;

public:
  WorklistGlue(mlir::ModuleOp module, mlir::PatternRewriter &builder,
               DropGlueSymbols *symbols, mlir::Location loc,
               bool tailRecursiveDrops = true)
      : module(module), builder(builder), symbols(symbols), loc(loc),
        tailRecursiveDrops(tailRecursiveDrops) {
    auto target = module->getAttrOfType<mlir::StringAttr>(
        mlir::LLVM::LLVMDialect::getTargetTripleAttrName());
    this->tailRecursiveDrops &=
        !target || !llvm::Triple(target.getValue()).isWasm();
  }

  mlir::func::FuncOp function(mlir::Type type, WorklistRole role,
                              llvm::function_ref<void(mlir::Value)> body,
                              bool indexed = false) {
    auto direction = isForwardDrop(module) ? WorklistDirection::Forward
                                           : WorklistDirection::Backward;
    auto key = WorklistRoleAttr::get(builder.getContext(), role, direction);
    llvm::SmallVector<mlir::Type> args{type};
    if (indexed)
      args.push_back(builder.getIndexType());
    auto functionType = builder.getFunctionType(args, {});
    // The name hashes the printed signature, which is long for nested types.
    DropGlueSymbols ownSymbols;
    auto &known = symbols ? *symbols : ownSymbols;
    DropGlueSymbols::GlueKey glue{module, functionType, key};
    if (auto resolved = known.worklistGlue.lookup(glue))
      return resolved;
    std::string signature;
    llvm::raw_string_ostream stream(signature);
    printTypeWithRecordBodiesOnce(functionType, stream);
    auto nameSpace = std::format(
        "REUSSIR_DROP_{}_{}", std::string_view(stringifyWorklistRole(role)),
        std::string_view(stringifyWorklistDirection(direction)));
    auto name = mangledBlake3Symbol(nameSpace, signature);
    auto &table = known.tables.getSymbolTable(module);
    if (auto existing = table.lookup<mlir::func::FuncOp>(name))
      return known.worklistGlue[glue] = existing;
    mlir::OpBuilder::InsertionGuard guard(builder);
    builder.setInsertionPointToStart(module.getBody());
    auto function =
        mlir::func::FuncOp::create(builder, loc, name, functionType);
    function.setPrivate();
    function->setAttr(REUSSIR_WORKLIST_ROLE, key);
    function->setAttr(kWorklistGlueAttr, builder.getUnitAttr());
    function->setAttr("llvm.linkage",
                      builder.getAttr<mlir::LLVM::LinkageAttr>(
                          mlir::LLVM::linkage::Linkage::LinkonceODR));
    table.insert(function);
    known.worklistGlue[glue] = function;
    inheritSanitizerPassthrough(module, function);
    function.setArgAttr(0, "llvm.noalias", builder.getUnitAttr());
    function.setArgAttr(0, "llvm.nonnull", builder.getUnitAttr());
    function.setArgAttr(0, "llvm.noundef", builder.getUnitAttr());
    builder.setInsertionPointToStart(function.addEntryBlock());
    body(function.getArgument(0));
    mlir::func::ReturnOp::create(builder, loc);
    return function;
  }

  void schedule(mlir::func::FuncOp function, mlir::Value arg, bool run) {
    auto callee = mlir::FlatSymbolRefAttr::get(function.getSymNameAttr());
    if (run)
      ReussirDropRunOp::create(builder, loc, callee, arg);
    else
      ReussirDropDeferOp::create(builder, loc, callee, arg);
  }

  mlir::func::FuncOp walk(mlir::Type type) {
    return function(type, WorklistRole::Walk, [&](mlir::Value arg) {
      ReussirRefDropOp::create(builder, loc, arg, true, nullptr);
    });
  }

  // What releasing a value stored in line does at its visit. A `Leaf` holds
  // scalars and integers, released in place with no cleanup hook; `Boxes`
  // adds shared boxes, whose release can wait; anything else is `Ordered`.
  enum class Visit { Leaf, Boxes, Ordered };
  static Visit classify(mlir::Type type) {
    if (isTriviallyCopyable(type) || isRCGMPIntegerType(type))
      return Visit::Leaf;
    if (auto nullable = llvm::dyn_cast<NullableType>(type))
      type = nullable.getPtrTy();
    if (auto rc = llvm::dyn_cast<RcType>(type))
      return rc.getCapability() == Capability::shared &&
                     !llvm::isa<FFIObjectType, ClosureType>(rc.getElementType())
                 ? Visit::Boxes
                 : Visit::Ordered;
    auto record = llvm::dyn_cast<RecordType>(type);
    if (!record || !record.getComplete() || !record.isCompound())
      return Visit::Ordered;
    auto visit = Visit::Leaf;
    for (auto [member, field] :
         llvm::zip(record.getMembers(), record.getMemberIsField()))
      if (!field)
        visit = std::max(visit, classify(getProjectedType(member, false,
                                                          Capability::shared)));
    return visit;
  }

  // A leaf arm reaches no box, so it is released where it is found.
  bool dispatchLeaf(mlir::Value ref, llvm::function_ref<void()> onLeaf,
                    llvm::function_ref<void()> onOther) {
    auto refType = llvm::cast<RefType>(ref.getType());
    auto record = llvm::dyn_cast<RecordType>(refType.getElementType());
    if (!record || !record.isVariant() || !record.getComplete()) {
      return false;
    }
    llvm::SmallVector<bool> leaf;
    llvm::SmallVector<mlir::Attribute> tags;
    for (const auto &[i, member, field] :
         llvm::enumerate(record.getMembers(), record.getMemberIsField())) {
      leaf.push_back(field || classify(getProjectedType(member, false,
                                                        Capability::shared)) ==
                                  Visit::Leaf);
      tags.push_back(builder.getDenseI64ArrayAttr({int64_t(i)}));
    }
    if (!llvm::is_contained(leaf, true)) {
      return false;
    }
    auto dispatch = ReussirRecordDispatchOp::create(
        builder, loc, mlir::Type{}, ref, builder.getArrayAttr(tags),
        tags.size());
    mlir::OpBuilder::InsertionGuard guard(builder);
    for (const auto &[i, member, field] :
         llvm::enumerate(record.getMembers(), record.getMemberIsField())) {
      auto projected = getProjectedType(member, field, Capability::unspecified,
                                        refType.getAtomicKind());
      builder.createBlock(
          &dispatch.getRegions()[i], {},
          {RefType::get(builder.getContext(), projected,
                        Capability::unspecified, refType.getAtomicKind())},
          {loc});
      if (leaf[i]) {
        if (!field)
          visitInline(builder.getInsertionBlock()->getArgument(0),
                      [](mlir::Value) {});
        onLeaf();
      } else {
        onOther();
      }
      ReussirScfYieldOp::create(builder, loc, nullptr);
    }
    return true;
  }

  void drop(mlir::Value ref, bool run) {
    auto body = [&](mlir::Value arg) {
      auto enqueue = [&] { schedule(walk(arg.getType()), arg, run); };
      if (!dispatchLeaf(arg, [] {}, enqueue))
        enqueue();
    };
    if (run) {
      auto entry = function(ref.getType(), WorklistRole::Entry, body);
      mlir::func::CallOp::create(builder, loc, entry, mlir::ValueRange{ref});
    } else {
      body(ref);
    }
  }

  // Whether cleanup can finish in this frame without a queued continuation.
  //
  // | Type (trivial case checked first) | Returns true when |
  // |---|---|
  // | Trivially copyable | Always |
  // | Nonrecursive record | No observable cleanup |
  // | Recursive record | No observable cleanup; tailRecursiveDrops && !hasWorklistCleanup() |
  // | Rigid RC | Always |
  // | Other RC | Payload qualifies; a TailLoop record also needs canApplyTailDrop |
  // | Nullable | Wrapped pointer type qualifies |
  // | Array | No target; a zero extent or qualifying element type |
  // | Cell | No mutex, flatlock, or rwlock; element type qualifies |
  // | Other | Never |
  bool canFinishInline(mlir::Type type) const {
    if (isTriviallyCopyable(type))
      return true;
    return llvm::TypeSwitch<mlir::Type, bool>(type)
        .Case<RecordType>([&](RecordType record) {
          return !record.hasObservableCleanup() &&
                 (!record.hasRecursiveCleanup() ||
                  (tailRecursiveDrops && !record.hasWorklistCleanup()));
        })
        .Case<RcType>([&](RcType rc) {
          if (rc.getCapability() == Capability::rigid)
            return true;
          auto record = llvm::dyn_cast<RecordType>(rc.getElementType());
          if (record &&
              record.classifyRecordDrop() == RecordDropKind::TailLoop &&
              !canApplyTailDrop(rc))
            return false;
          return canFinishInline(rc.getElementType());
        })
        .Case<NullableType>([&](NullableType nullable) {
          return canFinishInline(nullable.getPtrTy());
        })
        .Case<ArrayType>([&](ArrayType array) {
          return !array.hasTargetAttr() &&
                 (llvm::is_contained(array.getShape(), 0) ||
                  canFinishInline(array.getElementType()));
        })
        .Case<CellType>([&](CellType cell) {
          return !cell.getMutex() && !cell.getFlatlock() && !cell.getRwlock() &&
                 canFinishInline(cell.getElementType());
        })
        .Default(false);
  }

  // Finish inline elements in this frame. Otherwise, save the next index
  // before scheduling a child so its cleanup finishes before traversal resumes.
  void array(mlir::Value ref) {
    auto refType = llvm::cast<RefType>(ref.getType());
    auto type = llvm::cast<ArrayType>(refType.getElementType());
    if (canFinishInline(type.getElementType())) {
      mlir::Value view = ReussirArrayViewOp::create(
          builder, loc, getArrayViewMemRefType(type), ref);
      [[maybe_unused]] auto result = emitArrayElementTraversal(
          view, builder, loc,
          [](mlir::OpBuilder &body, mlir::Location loc, mlir::Value element) {
            ReussirRefDropOp::create(body, loc, element);
            return mlir::success();
          },
          refType.getAtomicKind());
      assert(mlir::succeeded(result));
      return;
    }
    auto task = function(
        refType, WorklistRole::Array,
        [&](mlir::Value arg) {
          auto cursor = builder.getInsertionBlock()->getArgument(1);
          mlir::Value view = ReussirArrayViewOp::create(
              builder, loc, getArrayViewMemRefType(type), arg);
          llvm::SmallVector<mlir::Value> extents;
          mlir::Value total =
              mlir::arith::ConstantIndexOp::create(builder, loc, 1);
          for (auto [dim, extent] : llvm::enumerate(type.getShape())) {
            mlir::Value size =
                mlir::ShapedType::isDynamic(extent)
                    ? mlir::memref::DimOp::create(builder, loc, view,
                                                  static_cast<int64_t>(dim))
                          .getResult()
                    : mlir::arith::ConstantIndexOp::create(builder, loc, extent)
                          .getResult();
            extents.push_back(size);
            total = mlir::arith::MulIOp::create(builder, loc, total, size);
          }
          auto callback = llvm::cast<mlir::func::FuncOp>(
              builder.getInsertionBlock()->getParentOp());
          auto scheduleNext = [&](mlir::Value next) {
            ReussirDropDeferIndexedOp::create(
                builder, loc,
                mlir::FlatSymbolRefAttr::get(callback.getSymNameAttr()), arg,
                next);
          };
          auto project = [&](mlir::Value cursor) {
            llvm::SmallVector<mlir::Value> indices(extents.size());
            mlir::Value remaining = cursor;
            for (size_t dim = extents.size(); dim-- > 0;) {
              indices[dim] = mlir::arith::RemUIOp::create(
                  builder, loc, remaining, extents[dim]);
              remaining = mlir::arith::DivUIOp::create(builder, loc, remaining,
                                                       extents[dim]);
            }
            mlir::Value element = view;
            for (auto [dim, index] : llvm::enumerate(indices)) {
              mlir::Type projected =
                  dim + 1 == indices.size()
                      ? mlir::Type(RefType::get(
                            builder.getContext(), type.getElementType(),
                            Capability::unspecified, refType.getAtomicKind()))
                      : mlir::Type(getProjectedArrayViewType(
                            llvm::cast<mlir::MemRefType>(element.getType())));
              element = ReussirArrayProjectOp::create(builder, loc, projected,
                                                      element, index);
            }
            return element;
          };
          mlir::Value one =
              mlir::arith::ConstantIndexOp::create(builder, loc, 1);
          auto elementType = type.getElementType();
          if (auto nullable = llvm::dyn_cast<NullableType>(elementType))
            elementType = nullable.getPtrTy();
          if (auto rc = llvm::dyn_cast<RcType>(elementType);
              rc && rc.getCapability() == Capability::shared &&
              !(rc.getAtomicKind() == AtomicKind::atomic &&
                llvm::isa<FFIObjectType, ClosureType>(rc.getElementType()))) {
            auto loop = mlir::scf::WhileOp::create(
                builder, loc, mlir::TypeRange{builder.getIndexType()},
                mlir::ValueRange{cursor});
            mlir::OpBuilder::InsertionGuard guard(builder);
            auto *before =
                builder.createBlock(&loop.getBefore(), loop.getBefore().end(),
                                    {builder.getIndexType()}, {loc});
            mlir::Value position = before->getArgument(0);
            mlir::Value present = mlir::arith::CmpIOp::create(
                builder, loc, mlir::arith::CmpIPredicate::ult, position, total);
            mlir::scf::ConditionOp::create(builder, loc, present,
                                           mlir::ValueRange{position});
            auto *after =
                builder.createBlock(&loop.getAfter(), loop.getAfter().end(),
                                    {builder.getIndexType()}, {loc});
            position = after->getArgument(0);
            mlir::Value next =
                mlir::arith::AddIOp::create(builder, loc, position, one);
            mlir::Value child = ReussirRefLoadOp::create(
                builder, loc, type.getElementType(), project(position));
            mlir::Value dead = deadTest(child);
            auto branch = mlir::scf::IfOp::create(builder, loc, dead, false);
            {
              mlir::OpBuilder::InsertionGuard guard(builder);
              builder.setInsertionPointToStart(branch.thenBlock());
              scheduleNext(next);
              if (auto nullable = llvm::dyn_cast<NullableType>(child.getType()))
                child = ReussirNullableCoerceOp::create(
                    builder, loc, nullable.getPtrTy(), child);
              release(child, false);
            }
            mlir::Value resume =
                mlir::arith::SelectOp::create(builder, loc, dead, total, next);
            mlir::scf::YieldOp::create(builder, loc, mlir::ValueRange{resume});
            return;
          }
          mlir::Value present = mlir::arith::CmpIOp::create(
              builder, loc, mlir::arith::CmpIPredicate::ult, cursor, total);
          auto branch = mlir::scf::IfOp::create(builder, loc, present, false);
          mlir::OpBuilder::InsertionGuard guard(builder);
          builder.setInsertionPointToStart(branch.thenBlock());
          scheduleNext(mlir::arith::AddIOp::create(builder, loc, cursor, one));
          ReussirRefDropOp::create(builder, loc, project(cursor));
        },
        true);
    ReussirDropDeferIndexedOp::create(
        builder, loc, mlir::FlatSymbolRefAttr::get(task.getSymNameAttr()), ref,
        mlir::arith::ConstantIndexOp::create(builder, loc, 0));
  }

  void free(mlir::Value rc) {
    auto task =
        function(rc.getType(), WorklistRole::Free, [&](mlir::Value owner) {
          emitBoxFree(owner, loc, module, builder);
        });
    schedule(task, rc, false);
  }

  // Whether `releasePure` serves the record. It decrements every box first,
  // as the backward walk does: there it serves each arm that holds a box or
  // an integer. The forward walk does not, so there no hook may be in reach.
  bool canReleasePure(RecordType record) const {
    if (!record.getComplete())
      return false;
    bool forward = isForwardDrop(module);
    if (forward && record.hasObservableCleanup())
      return false;
    if (record.isCompound())
      return classify(record) != Visit::Ordered;
    unsigned pure = 0, other = 0;
    for (auto [member, field] :
         llvm::zip(record.getMembers(), record.getMemberIsField())) {
      auto type = getProjectedType(member, false, Capability::shared);
      if (field || isTriviallyCopyable(type))
        continue;
      ++(classify(type) != Visit::Ordered ? pure : other);
    }
    return other == 0 || (!forward && pure != 0);
  }

  // Drop one reference and report whether the child needs release.
  mlir::Value deadTest(mlir::Value child) {
    auto i1 = builder.getI1Type();
    // `cond ? value() : false`
    auto guarded = [&](mlir::Value cond,
                       llvm::function_ref<mlir::Value()> value) {
      auto branch = mlir::scf::IfOp::create(builder, loc, mlir::TypeRange{i1},
                                            cond, true, true);
      mlir::OpBuilder::InsertionGuard guard(builder);
      builder.setInsertionPointToStart(branch.thenBlock());
      mlir::scf::YieldOp::create(builder, loc, mlir::ValueRange{value()});
      builder.setInsertionPointToStart(branch.elseBlock());
      mlir::Value no = mlir::arith::ConstantIntOp::create(builder, loc, i1, 0);
      mlir::scf::YieldOp::create(builder, loc, mlir::ValueRange{no});
      return branch.getResult(0);
    };
    if (auto nullable = llvm::dyn_cast<NullableType>(child.getType()))
      return guarded(ReussirNullableCheckOp::create(builder, loc, child), [&] {
        return deadTest(ReussirNullableCoerceOp::create(
            builder, loc, nullable.getPtrTy(), child));
      });
    auto type = llvm::cast<RcType>(child.getType());
    auto test = [&]() -> mlir::Value {
      bool atomic = type.getAtomicKind() == AtomicKind::atomic;
      mlir::Value count =
          atomic
              ? ReussirRcFetchSubOp::create(builder, loc, child).getRefCount()
              : ReussirRcFetchOp::create(builder, loc, child).getRefCount();
      mlir::Value one = mlir::arith::ConstantIndexOp::create(builder, loc, 1);
      mlir::Value unique = mlir::arith::CmpIOp::create(
          builder, loc, mlir::arith::CmpIPredicate::eq, count, one);
      if (!atomic) {
        auto branch = mlir::scf::IfOp::create(builder, loc, unique, true);
        mlir::OpBuilder::InsertionGuard guard(builder);
        builder.setInsertionPointToStart(branch.elseBlock());
        ReussirRcSetOp::create(
            builder, loc, child,
            mlir::arith::SubIOp::create(builder, loc, count, one));
      }
      return unique;
    };
    // An immediate owns no memory (see emitDecrement).
    if (module->hasAttr(kSpecialPtrTagAttr) &&
        type.mayCarrySpecialPointerTag()) {
      mlir::Value immediate =
          ReussirRcIsImmediateOp::create(builder, loc, i1, child);
      mlir::Value yes = mlir::arith::ConstantIntOp::create(builder, loc, i1, 1);
      return guarded(mlir::arith::XOrIOp::create(builder, loc, immediate, yes),
                     test);
    }
    return test();
  }

  void tailRelease(mlir::Value child) {
    if (auto nullable = llvm::dyn_cast<NullableType>(child.getType()))
      child = ReussirNullableCoerceOp::create(builder, loc, nullable.getPtrTy(),
                                              child);
    auto call = mlir::func::CallOp::create(
        builder, loc, releaseFunction(llvm::cast<RcType>(child.getType())),
        mlir::ValueRange{child});
    call->setAttr(kMustTailCallAttr, builder.getUnitAttr());
  }

  // Whether releasing a box of `payload` only releases integers in place
  // and frees the box: a leaf, or a variant whose arms are all leaves.
  static bool releasesInPlace(mlir::Type payload) {
    auto record = llvm::dyn_cast<RecordType>(payload);
    if (!record || !record.isVariant() || !record.getComplete())
      return classify(payload) == Visit::Leaf;
    return llvm::all_of(
        llvm::zip(record.getMembers(), record.getMemberIsField()),
        [](auto arm) {
          auto [member, field] = arm;
          return !field &&
                 classify(getProjectedType(member, false,
                                           Capability::shared)) == Visit::Leaf;
        });
  }

  // Release the integers stored in line in `slot` and hand its boxes to
  // `onBox`. Only for a slot that `classify` does not call `Ordered`.
  void visitInline(mlir::Value slot,
                   llvm::function_ref<void(mlir::Value)> onBox) {
    auto slotType = llvm::cast<RefType>(slot.getType());
    auto valueType = slotType.getElementType();
    if (isTriviallyCopyable(valueType))
      return;
    if (isRCGMPIntegerType(valueType)) {
      ReussirRefDropOp::create(builder, loc, slot);
      return;
    }
    if (auto record = llvm::dyn_cast<RecordType>(valueType)) {
      assert(record.isCompound());
      for (const auto &[i, member, field] :
           llvm::enumerate(record.getMembers(), record.getMemberIsField())) {
        if (field)
          continue;
        auto projected = getProjectedType(
            member, false, Capability::unspecified, slotType.getAtomicKind());
        visitInline(
            ReussirRefProjectOp::create(
                builder, loc,
                RefType::get(builder.getContext(), projected,
                             Capability::unspecified, slotType.getAtomicKind()),
                slot, builder.getIndexAttr(i)),
            onBox);
      }
      return;
    }
    onBox(ReussirRefLoadOp::create(builder, loc, valueType, slot));
  }

  // Collect children before freeing the parent, then defer siblings and
  // continue directly with one child. No member runs a cleanup hook at its
  // visit; an arm that does keeps the ordered backward release.
  void releasePure(mlir::Value ref, mlir::Value box) {
    auto refType = llvm::cast<RefType>(ref.getType());
    auto type = refType.getElementType();
    if (auto record = llvm::dyn_cast<RecordType>(type);
        record && record.isVariant()) {
      llvm::SmallVector<mlir::Attribute> tags;
      for (size_t i = 0; i < record.getMembers().size(); ++i)
        tags.push_back(builder.getDenseI64ArrayAttr({int64_t(i)}));
      auto dispatch = ReussirRecordDispatchOp::create(
          builder, loc, mlir::Type{}, ref, builder.getArrayAttr(tags),
          tags.size());
      mlir::OpBuilder::InsertionGuard guard(builder);
      for (const auto &[i, member, field] :
           llvm::enumerate(record.getMembers(), record.getMemberIsField())) {
        auto projected = getProjectedType(
            member, field, Capability::unspecified, refType.getAtomicKind());
        auto *arm = builder.createBlock(
            &dispatch.getRegions()[i], {},
            {RefType::get(builder.getContext(), projected,
                          Capability::unspecified, refType.getAtomicKind())},
            {loc});
        if (field)
          emitBoxFree(box, loc, module, builder);
        else if (classify(getProjectedType(
                     member, false, Capability::shared)) != Visit::Ordered)
          releasePure(arm->getArgument(0), box);
        else {
          assert(!isForwardDrop(module));
          ReussirRefDropOp::create(builder, loc, arm->getArgument(0), true,
                                   nullptr);
          emitBoxFree(box, loc, module, builder);
        }
        ReussirScfYieldOp::create(builder, loc, nullptr);
      }
      return;
    }
    llvm::SmallVector<mlir::Value> children, dead;
    visitInline(ref, [&](mlir::Value child) {
      children.push_back(child);
      dead.push_back(deadTest(child));
    });
    emitBoxFree(box, loc, module, builder);
    if (children.empty())
      return;
    if (isForwardDrop(module)) {
      std::reverse(children.begin(), children.end());
      std::reverse(dead.begin(), dead.end());
    }
    auto defer = [&](size_t i) {
      auto branch = mlir::scf::IfOp::create(builder, loc, dead[i], false);
      mlir::OpBuilder::InsertionGuard guard(builder);
      builder.setInsertionPointToStart(branch.thenBlock());
      mlir::Value child = children[i];
      if (auto nullable = llvm::dyn_cast<NullableType>(child.getType()))
        child = ReussirNullableCoerceOp::create(builder, loc,
                                                nullable.getPtrTy(), child);
      release(child, false);
    };
    size_t first = children.size() > 2 ? children.size() - 2 : 0;
    for (size_t i = 0; i < first; ++i)
      defer(i);
    // Leave one continuation in the caller instead of pushing and popping it.
    auto continueAt = [&](auto &&self, size_t n) -> void {
      if (n == first)
        return;
      auto branch =
          mlir::scf::IfOp::create(builder, loc, dead[n - 1], n > first + 1);
      mlir::OpBuilder::InsertionGuard guard(builder);
      builder.setInsertionPointToStart(branch.thenBlock());
      for (size_t i = first; i + 1 < n; ++i)
        defer(i);
      tailRelease(children[n - 1]);
      if (n > first + 1) {
        builder.setInsertionPointToStart(branch.elseBlock());
        self(self, n - 1);
      }
    };
    continueAt(continueAt, children.size());
  }

  // Release a dead box, including its payload and allocation.
  // For atomic closures and FFI objects, callers delegate without a prior
  // decrement so the vtable drop or cleanup hook owns the single fetch_sub.
  mlir::func::FuncOp releaseFunction(RcType type) {
    return function(type, WorklistRole::Release, [&](mlir::Value arg) {
      if (llvm::isa<FFIObjectType, ClosureType>(type.getElementType())) {
        auto dec = ReussirRcDecOp::create(builder, loc, NullableType{}, arg,
                                          mlir::IntegerAttr{},
                                          mlir::DenseI64ArrayAttr{});
        dec->setAttr(REUSSIR_NO_DEFER, builder.getUnitAttr());
        return;
      }
      if (isTriviallyCopyable(type.getElementType())) {
        emitBoxFree(arg, loc, module, builder);
        return;
      }
      auto refType =
          RefType::get(builder.getContext(), type.getElementType(),
                       Capability::unspecified, type.getAtomicKind());
      mlir::Value ref = ReussirRcBorrowOp::create(builder, loc, refType, arg);
      if (canFinishInline(type.getElementType())) {
        ReussirRefDropOp::create(builder, loc, ref, true, nullptr);
        emitBoxFree(arg, loc, module, builder);
        return;
      }
      auto record = llvm::dyn_cast<RecordType>(type.getElementType());
      auto target = module->getAttrOfType<mlir::StringAttr>(
          mlir::LLVM::LLVMDialect::getTargetTripleAttrName());
      if (record && canReleasePure(record) &&
          (!target || !llvm::Triple(target.getValue()).isWasm())) {
        releasePure(ref, arg);
        return;
      }
      if (isForwardDrop(module)) {
        free(arg);
        auto call = mlir::func::CallOp::create(builder, loc, walk(refType),
                                               mlir::ValueRange{ref});
        auto triple = module->getAttrOfType<mlir::StringAttr>(
            mlir::LLVM::LLVMDialect::getTargetTripleAttrName());
        if (!triple || !llvm::Triple(triple.getValue()).isWasm())
          call->setAttr(kMustTailCallAttr, builder.getUnitAttr());
      } else {
        ReussirRefDropOp::create(builder, loc, ref, true, nullptr);
        emitBoxFree(arg, loc, module, builder);
      }
    });
  }

  void release(mlir::Value rc, bool run) {
    auto type = llvm::cast<RcType>(rc.getType());
    auto payload = type.getElementType();
    if (isTriviallyCopyable(payload)) {
      emitBoxFree(rc, loc, module, builder);
      return;
    }
    auto task = releaseFunction(type);
    if (canFinishInline(payload)) {
      mlir::func::CallOp::create(builder, loc, task, mlir::ValueRange{rc});
      return;
    }
    auto enqueue = [&] {
      if (!run && !llvm::isa<FFIObjectType, ClosureType>(payload))
        ReussirRcDeferOp::create(
            builder, loc, mlir::FlatSymbolRefAttr::get(task.getSymNameAttr()),
            rc);
      else
        schedule(task, rc, run);
    };
    if (!llvm::isa<RecordType>(payload)) {
      enqueue();
      return;
    }
    auto refType = RefType::get(builder.getContext(), payload,
                                Capability::unspecified, type.getAtomicKind());
    mlir::Value ref = ReussirRcBorrowOp::create(builder, loc, refType, rc);
    if (!dispatchLeaf(
            ref, [&] { emitBoxFree(rc, loc, module, builder); }, enqueue))
      enqueue();
  }
};
} // namespace

void emitWorklistDrop(mlir::Value ref, mlir::Location loc,
                      mlir::PatternRewriter &rewriter, DropGlueSymbols *symbols,
                      bool run) {
  WorklistGlue(rewriter.getInsertionBlock()
                   ->getParentOp()
                   ->getParentOfType<mlir::ModuleOp>(),
               rewriter, symbols, loc)
      .drop(ref, run);
}
void emitWorklistRelease(mlir::Value rc, mlir::Location loc,
                         mlir::PatternRewriter &rewriter,
                         DropGlueSymbols *symbols, bool run,
                         bool tailRecursiveDrops) {
  WorklistGlue(rewriter.getInsertionBlock()
                   ->getParentOp()
                   ->getParentOfType<mlir::ModuleOp>(),
               rewriter, symbols, loc, tailRecursiveDrops)
      .release(rc, run);
}

// Keep cleanup entry points callable from outside a drain while allowing their
// worker bodies to enqueue work in an existing scope.
mlir::LogicalResult prepareWorklistDropBridges(mlir::ModuleOp module,
                                               mlir::PatternRewriter &rewriter,
                                               DropGlueSymbols &symbols) {
  llvm::SmallVector<mlir::func::FuncOp> functions;
  for (auto function : module.getOps<mlir::func::FuncOp>())
    if (!function.isExternal() && (function->hasAttr(REUSSIR_CLOSURE_DROP) ||
                                   function->hasAttr(REUSSIR_FOREIGN_DROP)))
      functions.push_back(function);
  for (auto function : functions) {
    bool closure = function->hasAttr(REUSSIR_CLOSURE_DROP);
    if (closure) {
      auto rc = llvm::dyn_cast<RcType>(function.getArgument(0).getType());
      auto box = rc ? llvm::dyn_cast<ClosureBoxType>(rc.getElementType())
                    : ClosureBoxType{};
      if (box && llvm::all_of(box.getPayloadTypes(), isTriviallyCopyable)) {
        function->removeAttr(REUSSIR_CLOSURE_DROP);
        continue;
      }
    } else if (auto rc =
                   llvm::dyn_cast<RcType>(function.getArgument(0).getType());
               rc && !rc.isRegional() &&
               WorklistGlue::releasesInPlace(rc.getElementType())) {
      // Releasing such a box releases its integers in place and frees it:
      // no work to enqueue, no scope.
      function->removeAttr(REUSSIR_FOREIGN_DROP);
      continue;
    }
    auto order = isForwardDrop(module) ? "forward" : "backward";
    auto name = std::format("{}.worklist.{}",
                            std::string_view(function.getSymName()), order);
    rewriter.setInsertionPoint(function);
    auto worker = mlir::func::FuncOp::create(rewriter, function.getLoc(), name,
                                             function.getFunctionType());
    worker->setAttrs(function->getAttrs());
    mlir::SymbolTable::setSymbolName(worker, name);
    worker.setPrivate();
    worker->setAttr("llvm.linkage",
                    rewriter.getAttr<mlir::LLVM::LinkageAttr>(
                        mlir::LLVM::linkage::Linkage::Internal));
    worker->removeAttr(REUSSIR_CLOSURE_DROP);
    worker->removeAttr(REUSSIR_FOREIGN_DROP);
    worker->setAttr(kWorklistGlueAttr, rewriter.getUnitAttr());
    symbols.tables.getSymbolTable(module).insert(worker);
    function->removeAttr(REUSSIR_CLOSURE_DROP);
    function->removeAttr(REUSSIR_FOREIGN_DROP);

    // Closure drop functions start with an `emitRcReleaseBranch` `scf.if` whose
    // `then` block drops the dead box. Move only that `then` block into the
    // worklist worker and keep the refcount decrement in the entry function so
    // non-final drops return without calling `__reussir_drop_join_or_run`.
    mlir::scf::IfOp closureReleaseIf;
    if (closure && function.getBody().hasOneBlock()) {
      for (mlir::Operation &op : function.getBody().front()) {
        if (auto ifOp = llvm::dyn_cast<mlir::scf::IfOp>(op)) {
          closureReleaseIf = ifOp;
          break;
        }
      }
    }
    if (closureReleaseIf) {
      mlir::Block *workerEntry = worker.addEntryBlock();
      mlir::Block &thenBlock = closureReleaseIf.getThenRegion().front();
      mlir::Operation *thenYield = thenBlock.getTerminator();
      workerEntry->getOperations().splice(
          workerEntry->end(), thenBlock.getOperations(), thenBlock.begin(),
          thenYield->getIterator());
      rewriter.replaceUsesWithIf(function.getArgument(0), worker.getArgument(0),
                                 [&](mlir::OpOperand &use) {
                                   return worker->isAncestor(use.getOwner());
                                 });
      rewriter.setInsertionPointToEnd(workerEntry);
      mlir::func::ReturnOp::create(rewriter, function.getLoc());
      rewriter.setInsertionPoint(thenYield);
      ReussirDropJoinOp::create(
          rewriter, function.getLoc(),
          mlir::FlatSymbolRefAttr::get(worker.getSymNameAttr()),
          function.getArgument(0));
    } else {
      worker.getBody().takeBody(function.getBody());
      rewriter.setInsertionPointToStart(function.addEntryBlock());
      auto arg = function.getArgument(0);
      auto rc = llvm::dyn_cast<RcType>(arg.getType());
      mlir::scf::IfOp branch;
      if (!closure && rc && rc.getCapability() == Capability::shared &&
          rc.getAtomicKind() == AtomicKind::normal &&
          !llvm::isa<FFIObjectType, ClosureType>(rc.getElementType())) {
        // Non-final decrements need no destruction scope.
        auto count = ReussirRcFetchOp::create(rewriter, function.getLoc(), arg);
        auto one = mlir::arith::ConstantIndexOp::create(rewriter,
                                                        function.getLoc(), 1);
        auto unique = mlir::arith::CmpIOp::create(
            rewriter, function.getLoc(), mlir::arith::CmpIPredicate::eq,
            count.getRefCount(), one);
        branch =
            mlir::scf::IfOp::create(rewriter, function.getLoc(), unique, true);
        rewriter.setInsertionPointToStart(branch.elseBlock());
        mlir::func::CallOp::create(rewriter, function.getLoc(), worker,
                                   mlir::ValueRange{arg});
        rewriter.setInsertionPointToStart(branch.thenBlock());
      }
      ReussirDropJoinOp::create(
          rewriter, function.getLoc(),
          mlir::FlatSymbolRefAttr::get(worker.getSymNameAttr()), arg);
      if (branch)
        rewriter.setInsertionPointAfter(branch);
      mlir::func::ReturnOp::create(rewriter, function.getLoc());
    }
    if (!closure || !isForwardDrop(module))
      continue;
    // Queue the box free first, then captures in reverse, for forward LIFO
    // cleanup.
    llvm::SmallVector<ReussirRefDropOp> drops;
    ReussirTokenFreeOp free;
    worker.walk([&](ReussirRefDropOp drop) { drops.push_back(drop); });
    worker.walk([&](ReussirTokenFreeOp op) { free = op; });
    auto token = free.getToken().getDefiningOp<ReussirRcReinterpretOp>();
    rewriter.setInsertionPoint(free);
    WorklistGlue(module, rewriter, &symbols, free.getLoc())
        .free(token.getRcPtr());
    auto target = module->getAttrOfType<mlir::StringAttr>(
        mlir::LLVM::LLVMDialect::getTargetTripleAttrName());
    for (auto drop : llvm::reverse(drops)) {
      auto branch = drop->getParentOfType<mlir::scf::IfOp>();
      branch->moveBefore(free);
      mlir::OpBuilder::InsertionGuard guard(rewriter);
      rewriter.setInsertionPoint(drop);
      if (drop == drops.front() &&
          (!target || !llvm::Triple(target.getValue()).isWasm())) {
        auto walk = WorklistGlue(module, rewriter, &symbols, drop.getLoc())
                        .walk(drop.getRef().getType());
        auto call = mlir::func::CallOp::create(rewriter, drop.getLoc(), walk,
                                               mlir::ValueRange{drop.getRef()});
        call->setAttr(kMustTailCallAttr, rewriter.getUnitAttr());
      } else {
        emitWorklistDrop(drop.getRef(), drop.getLoc(), rewriter, &symbols);
      }
      rewriter.eraseOp(drop);
    }
    rewriter.eraseOp(free);
    rewriter.eraseOp(token);
  }
  return mlir::success();
}

void emitWorklistArrayDrop(mlir::Value ref, mlir::Location loc,
                           mlir::PatternRewriter &rewriter,
                           DropGlueSymbols *symbols, bool tailRecursiveDrops) {
  WorklistGlue(rewriter.getInsertionBlock()
                   ->getParentOp()
                   ->getParentOfType<mlir::ModuleOp>(),
               rewriter, symbols, loc, tailRecursiveDrops)
      .array(ref);
}

void emitWorklistDecrement(mlir::Value rc, mlir::Location loc,
                           mlir::PatternRewriter &rewriter,
                           DropGlueSymbols *symbols, bool run,
                           bool tailRecursiveDrops) {
  auto type = llvm::cast<RcType>(rc.getType());
  auto module = rewriter.getInsertionBlock()
                    ->getParentOp()
                    ->getParentOfType<mlir::ModuleOp>();
  auto target = module->getAttrOfType<mlir::StringAttr>(
      mlir::LLVM::LLVMDialect::getTargetTripleAttrName());
  if (auto record = llvm::dyn_cast<RecordType>(type.getElementType());
      record && tailRecursiveDrops && !record.hasObservableCleanup() &&
      (!target || !llvm::Triple(target.getValue()).isWasm()) &&
      emitTailDropRelease(rc, loc, module, rewriter,
                          symbols ? &symbols->tables : nullptr))
    return;
  mlir::OpBuilder::InsertionGuard guard(rewriter);
  if (module->hasAttr(kSpecialPtrTagAttr) && type.mayCarrySpecialPointerTag()) {
    mlir::Value immediate =
        ReussirRcIsImmediateOp::create(rewriter, loc, rewriter.getI1Type(), rc);
    auto branch = mlir::scf::IfOp::create(rewriter, loc, immediate, true);
    rewriter.setInsertionPointToStart(branch.elseBlock());
  }
  // Atomic closures and FFI objects decrement inside their own drop hook;
  // pre-decrementing here would leave a zero count before that hook runs.
  if (type.getAtomicKind() == AtomicKind::atomic &&
      llvm::isa<FFIObjectType, ClosureType>(type.getElementType())) {
    emitWorklistRelease(rc, loc, rewriter, symbols, run, tailRecursiveDrops);
    return;
  }
  emitRcReleaseBranch(rewriter, loc, rc,
                      [&](mlir::OpBuilder &, mlir::Location) {
                        emitWorklistRelease(rc, loc, rewriter, symbols, run,
                                            tailRecursiveDrops);
                      });
}
} // namespace reussir
