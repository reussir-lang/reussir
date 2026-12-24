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
/// This file implements lowering of Reussir debug info attributes to LLVM DI.
///
//===----------------------------------------------------------------------===//

#include "Reussir/Conversion/BasicOpsLowering.h"
#include "Reussir/IR/ReussirAttrs.h"
#include "Reussir/IR/ReussirOps.h"

#include <llvm/ADT/DenseMap.h>
#include <llvm/ADT/DenseSet.h>
#include <llvm/ADT/TypeSwitch.h>
#include <llvm/BinaryFormat/Dwarf.h>
#include <llvm/Support/MathExtras.h>
#include <llvm/Support/Path.h>
#include <llvm/Support/TypeSize.h>
#include <mlir/Dialect/LLVMIR/LLVMAttrs.h>
#include <mlir/Dialect/LLVMIR/LLVMDialect.h>
#include <mlir/IR/BuiltinOps.h>
#include <mlir/Support/CyclicReplacerCache.h>

namespace reussir {

#define GEN_PASS_DEF_REUSSIRDEBUGINFOCONVERSIONPASS
#include "Reussir/Conversion/Passes.h.inc"

namespace {

// Helper function to extract line and column from MLIR locations.
// Walks through FusedLoc to find the first FileLineColLoc with valid line info.
std::pair<unsigned, unsigned> extractLineCol(mlir::Location loc) {
  if (auto fileLoc = llvm::dyn_cast<mlir::FileLineColLoc>(loc))
    return {fileLoc.getLine(), fileLoc.getColumn()};
  if (auto fusedLoc = llvm::dyn_cast<mlir::FusedLoc>(loc)) {
    for (auto inner : fusedLoc.getLocations()) {
      auto [line, col] = extractLineCol(inner);
      if (line != 0)
        return {line, col};
    }
  }
  if (auto nameLoc = llvm::dyn_cast<mlir::NameLoc>(loc))
    return extractLineCol(nameLoc.getChildLoc());
  if (auto callSiteLoc = llvm::dyn_cast<mlir::CallSiteLoc>(loc))
    return extractLineCol(callSiteLoc.getCallee());
  return {0, 0};
}

mlir::Type getUnderlyingTypeFromDbgAttr(mlir::Attribute dbgAttr) {
  return llvm::TypeSwitch<mlir::Attribute, mlir::Type>(dbgAttr)
      .template Case<DBGFPTypeAttr>(
          [](DBGFPTypeAttr fptAttr) { return fptAttr.getInnerType(); })
      .template Case<DBGIntTypeAttr>(
          [](DBGIntTypeAttr intAttr) { return intAttr.getInnerType(); })
      .template Case<DBGBoxedTypeAttr>([](DBGBoxedTypeAttr boxed) {
        return getUnderlyingTypeFromDbgAttr(boxed.getDbgType());
      })
      .template Case<DBGRecordTypeAttr>(
          [](DBGRecordTypeAttr recAttr) { return recAttr.getUnderlyingType(); })
      .Default([](auto attr) { return mlir::Type{}; });
}

// Whether `boxed` wraps a fused-header variant record (`{i32 count-slot,
// i32 tag, payload}` — see TypeConverter). Such a record's debug composite
// describes the TAG-FIRST VIEW (base at the tag, 4 bytes into the record):
// the discriminant must sit at offset 0 of the composite or lldb's variant
// parser misreads it (see the variant emission below). Regional boxes carry
// their three-word header in front of the record; shared boxes of a
// fused-header record ARE the record.
bool boxedFusedVariant(DBGBoxedTypeAttr boxed) {
  auto recordTy = llvm::dyn_cast_if_present<RecordType>(
      getUnderlyingTypeFromDbgAttr(boxed.getDbgType()));
  return recordTy && recordTy.hasFusedHeader();
}

// Byte offset from the box pointer to the data the payload's debug composite
// describes: the tag-first view for a fused-header variant, the payload
// itself otherwise, past a regional box's three-word `{status, next, vtable}`
// header (a shared non-fused box has a one-word refcount header; a shared
// fused box has none — the record overlays it).
uint64_t boxedViewOffset(const mlir::DataLayout &dataLayout,
                         mlir::MLIRContext *ctx, DBGBoxedTypeAttr boxed,
                         mlir::Type payloadTy) {
  uint64_t indexSize = dataLayout.getTypeSize(mlir::IndexType::get(ctx));
  uint64_t payloadAlign = dataLayout.getTypeABIAlignment(payloadTy);
  if (boxedFusedVariant(boxed)) {
    uint64_t recordStart =
        boxed.getRegional() ? llvm::alignTo(3 * indexSize, payloadAlign) : 0;
    return recordStart + 4;
  }
  uint64_t headerWords = boxed.getRegional() ? 3 : 1;
  return llvm::alignTo(headerWords * indexSize, payloadAlign);
}

// The translations of the record debug types of one module. Record debug types
// form a DAG: one record can occur many times in the types of a program. The
// cache keeps the translation of each record, so the pass translates a record
// once per file.
//
// A recursive record refers back to itself. The frontend puts a memberless
// placeholder with the same name at the recursion point. MLIR attributes are
// immutable and cannot reference themselves directly, so the cycle is
// expressed with the `DIRecursiveTypeAttrInterface`: the enclosing composite
// gets a `recId`, and the placeholder becomes `getRecSelf(recId)`, which LLVM
// ties back to the enclosing composite. `mlir::CyclicReplacerCache` keeps a
// translation that holds such a reference only while the enclosing record is
// open.
class DebugTypeCache {
  using Key = std::pair<DBGRecordTypeAttr, mlir::LLVM::DIFileAttr>;
  using Records = mlir::CyclicReplacerCache<Key, mlir::Attribute>;

public:
  explicit DebugTypeCache(mlir::ModuleOp moduleOp)
      : dataLayout(moduleOp),
        records([this](Key key) { return recSelf(key); }) {}
  DebugTypeCache(const DebugTypeCache &) = delete;
  DebugTypeCache &operator=(const DebugTypeCache &) = delete;

  // One data layout for the module, so that its size cache stays valid.
  const mlir::DataLayout &getDataLayout() const { return dataLayout; }

  // The translation of one record in one file. The record is open from the
  // construction of this object until `resolve` or the destructor.
  class Record {
  public:
    Record(DebugTypeCache &cache, DBGRecordTypeAttr recAttr,
           mlir::LLVM::DIFileAttr diFile)
        : cache(cache), key(cache.resolvePlaceholder(recAttr), diFile),
          entry(cache.records.lookupOrInit(key)) {
      if (!entry.get())
        cache.open.insert({recAttr.getDbgName(), recAttr});
    }
    Record(const Record &) = delete;
    Record &operator=(const Record &) = delete;
    // A record that is left open has no translation.
    ~Record() {
      if (!entry.get())
        resolve(nullptr);
    }

    // The kept translation, or the placeholder if the record is open already.
    const std::optional<mlir::Attribute> &get() const { return entry.get(); }

    // Keeps `composite` as the translation and returns it. The composite gets
    // the `recId` of this record if a placeholder refers to it.
    mlir::Attribute resolve(mlir::LLVM::DICompositeTypeAttr composite) {
      cache.open.erase(key.first.getDbgName());
      if (composite && entry.wasRepeated())
        composite = mlir::cast<mlir::LLVM::DICompositeTypeAttr>(
            composite.withRecId(cache.recIds.lookup(key)));
      entry.resolve(composite);
      return composite;
    }

  private:
    DebugTypeCache &cache;
    Key key;
    Records::CacheEntry entry;
  };

private:
  // Returns the open record that `recAttr` stands for: a record that has the
  // name of an open record is its placeholder.
  DBGRecordTypeAttr resolvePlaceholder(DBGRecordTypeAttr recAttr) const {
    auto it = open.find(recAttr.getDbgName());
    return it == open.end() ? recAttr : it->second;
  }

  // Returns the placeholder for the open record `key`.
  mlir::Attribute recSelf(Key key) {
    mlir::DistinctAttr &recId = recIds[key];
    if (!recId)
      recId = mlir::DistinctAttr::create(
          mlir::UnitAttr::get(key.first.getContext()));
    return mlir::LLVM::DICompositeTypeAttr::getRecSelf(recId);
  }

  mlir::DataLayout dataLayout;
  Records records;
  // The records that are being translated, by name.
  llvm::DenseMap<mlir::StringAttr, DBGRecordTypeAttr> open;
  llvm::DenseMap<Key, mlir::DistinctAttr> recIds;
};

template <typename RetType = mlir::Attribute>
RetType translateDBGAttrToLLVM(mlir::ModuleOp moduleOp, mlir::Attribute dbgAttr,
                               mlir::LLVM::DIFileAttr diFile,
                               mlir::LLVM::DICompileUnitAttr diCU,
                               mlir::LLVM::DIScopeAttr funcScope,
                               mlir::Location loc, DebugTypeCache &types) {
  const mlir::DataLayout &dataLayout = types.getDataLayout();
  return llvm::dyn_cast_if_present<RetType>(
      llvm::TypeSwitch<mlir::Attribute, mlir::Attribute>(dbgAttr)
          .template Case<DBGFPTypeAttr>([&](DBGFPTypeAttr fptAttr) {
            auto sizeInBits =
                dataLayout.getTypeSizeInBits(fptAttr.getInnerType());
            return mlir::LLVM::DIBasicTypeAttr::get(
                moduleOp.getContext(), llvm::dwarf::DW_TAG_base_type,
                fptAttr.getDbgName(), sizeInBits, llvm::dwarf::DW_ATE_float);
          })
          .template Case<DBGIntTypeAttr>([&](DBGIntTypeAttr intAttr) {
            auto sizeInBits =
                dataLayout.getTypeSizeInBits(intAttr.getInnerType());
            // `bool` gets the boolean encoding so debuggers print
            // `true`/`false` instead of a character literal.
            unsigned encoding = intAttr.getIsSigned()
                                    ? llvm::dwarf::DW_ATE_signed
                                    : llvm::dwarf::DW_ATE_unsigned;
            if (intAttr.getDbgName() == "bool")
              encoding = llvm::dwarf::DW_ATE_boolean;
            return mlir::LLVM::DIBasicTypeAttr::get(
                moduleOp.getContext(), llvm::dwarf::DW_TAG_base_type,
                intAttr.getDbgName(), sizeInBits, encoding);
          })
          .template Case<DBGRecordTypeAttr>([&](DBGRecordTypeAttr recAttr)
                                                -> mlir::Attribute {
            auto *ctx = moduleOp.getContext();
            auto name = recAttr.getDbgName();

            // A record reached recursively reappears with the same name (the
            // frontend's forward-declared placeholder). If this name is already
            // being built, emit a `rec-self` placeholder tied to that
            // occurrence's `recId` instead of expanding again — LLVM resolves
            // it back to the enclosing composite, giving the recursive field a
            // real pointee type the debugger can descend.
            DebugTypeCache::Record record(types, recAttr, diFile);
            if (const std::optional<mlir::Attribute> &kept = record.get())
              return *kept;

            auto makeComposite =
                [&](unsigned tag, mlir::StringAttr name, uint64_t sizeInBits,
                    uint64_t alignInBits,
                    llvm::ArrayRef<mlir::LLVM::DINodeAttr> members)
                -> mlir::LLVM::DICompositeTypeAttr {
              return mlir::LLVM::DICompositeTypeAttr::get(
                  ctx, tag, name, /*file=*/diFile, /*line=*/0, diCU,
                  /*baseType=*/nullptr, /*flags=*/mlir::LLVM::DIFlags::Zero,
                  sizeInBits, alignInBits, /*dataLocation=*/nullptr,
                  /*rank=*/nullptr, /*allocated=*/nullptr,
                  /*associated=*/nullptr, /*identifier=*/mlir::StringAttr{},
                  /*discriminator=*/nullptr, members);
            };

            // The debug type, size, and alignment (bits) for one member. A
            // boxed (rc) member is a *pointer* to the payload composite — not
            // the composite inlined: the `DW_OP_deref` expression that presents
            // a boxed *variable* as its payload applies only to that variable's
            // slot, never to a field. Emitting it as a pointer is also what
            // keeps a recursive record (a field whose box points back to the
            // record) from sending the debugger into an unbounded layout
            // recursion.
            auto memberType = [&](mlir::Attribute typeAttr)
                -> std::optional<
                    std::tuple<mlir::LLVM::DITypeAttr, uint64_t, uint64_t>> {
              auto diType = translateDBGAttrToLLVM<mlir::LLVM::DITypeAttr>(
                  moduleOp, typeAttr, diFile, diCU, funcScope, loc, types);
              if (!diType)
                return std::nullopt;
              if (auto boxed = llvm::dyn_cast<DBGBoxedTypeAttr>(typeAttr)) {
                auto ptrTy = mlir::LLVM::LLVMPointerType::get(ctx);
                uint64_t ptrBits = dataLayout.getTypeSizeInBits(ptrTy);
                uint64_t ptrAlignBits =
                    dataLayout.getTypeABIAlignment(ptrTy) * 8;
                // The rc pointer aims at the box *header*, not the payload
                // view, and a member cannot carry the `DW_OP_deref`/skip
                // expression a variable would. So the pointee models the box
                // `{ header, value }` with `value` — the payload composite —
                // at the view offset: past the refcount word (one shared,
                // three regional), or at the tag (record + 4) for a
                // fused-header variant whose composite is the tag-first view.
                auto payloadUnderlying = getUnderlyingTypeFromDbgAttr(typeAttr);
                if (!payloadUnderlying)
                  return std::nullopt;
                uint64_t payloadBits =
                    dataLayout.getTypeSizeInBits(payloadUnderlying);
                uint64_t payloadAlignBytes =
                    dataLayout.getTypeABIAlignment(payloadUnderlying);
                uint64_t valueOffBytes =
                    boxedViewOffset(dataLayout, ctx, boxed, payloadUnderlying);
                uint64_t valueBits =
                    boxedFusedVariant(boxed) ? payloadBits - 32 : payloadBits;
                auto valueMember = mlir::LLVM::DIDerivedTypeAttr::get(
                    ctx, llvm::dwarf::DW_TAG_member,
                    mlir::StringAttr::get(ctx, "value"), /*file=*/nullptr,
                    /*line=*/0, /*scope=*/nullptr, diType, valueBits,
                    payloadAlignBytes * 8, valueOffBytes * 8,
                    /*address space=*/std::nullopt,
                    /*flags=*/mlir::LLVM::DIFlags::Zero,
                    /*extraData=*/nullptr);
                // Named `<record>$box` so the lldb formatters' `^_R` type
                // match engages on the wrapper (and its pointers) and can
                // collapse the box to its payload's active case.
                mlir::StringAttr boxName = mlir::StringAttr::get(ctx, "");
                if (auto payloadRec =
                        llvm::dyn_cast_if_present<DBGRecordTypeAttr>(
                            boxed.getDbgType()))
                  boxName = mlir::StringAttr::get(
                      ctx, payloadRec.getDbgName().getValue() + "$box");
                auto pointee =
                    makeComposite(llvm::dwarf::DW_TAG_structure_type, boxName,
                                  valueOffBytes * 8 + valueBits,
                                  payloadAlignBytes * 8, {valueMember});
                auto pointer = mlir::LLVM::DIDerivedTypeAttr::get(
                    ctx, llvm::dwarf::DW_TAG_pointer_type,
                    /*name=*/mlir::StringAttr{}, /*file=*/nullptr, /*line=*/0,
                    /*scope=*/nullptr, pointee, ptrBits, ptrAlignBits,
                    /*offsetInBits=*/0, /*address space=*/std::nullopt,
                    /*flags=*/mlir::LLVM::DIFlags::Zero,
                    /*extraData=*/nullptr);
                return std::make_tuple(
                    mlir::cast<mlir::LLVM::DITypeAttr>(pointer), ptrBits,
                    ptrAlignBits);
              }
              auto underlying = getUnderlyingTypeFromDbgAttr(typeAttr);
              if (!underlying)
                return std::nullopt;
              return std::make_tuple(
                  diType, dataLayout.getTypeSizeInBits(underlying),
                  dataLayout.getTypeABIAlignment(underlying) * 8);
            };

            auto sizeInBits =
                dataLayout.getTypeSizeInBits(recAttr.getUnderlyingType());
            auto alignInBits =
                dataLayout.getTypeABIAlignment(recAttr.getUnderlyingType()) * 8;

            // Physical field offsets (bits) for `count` fields with the given
            // sizes/alignments, starting at `baseBits`. Compound records are
            // *packed* — members laid out in descending storage-alignment
            // order (TypeConverter/getPackedOrder), not declaration order —
            // so the offsets must be accumulated along the packed order and
            // reported back per declared field. Falls back to declaration
            // order when the underlying record is unavailable (e.g. a layout
            // rebuilt from textual MIR).
            // The base is added AFTER packing: a fused-header variant's case
            // fields are view-relative (view base = the tag, 4 bytes into an
            // 8-aligned record), so aligning `base + offset` per field would
            // snap them past their real positions.
            auto physicalOffsets =
                [&](RecordType recTy, llvm::ArrayRef<uint64_t> fieldSizeBits,
                    llvm::ArrayRef<uint64_t> fieldAlignBits,
                    uint64_t baseBits) -> llvm::SmallVector<uint64_t> {
              llvm::SmallVector<uint32_t> order(fieldSizeBits.size());
              for (uint32_t i = 0; i < order.size(); ++i)
                order[i] = i;
              if (recTy && recTy.isCompound() &&
                  recTy.getMembers().size() == fieldSizeBits.size())
                order = recTy.getPackedOrder(dataLayout);
              llvm::SmallVector<uint64_t> offsets(fieldSizeBits.size());
              uint64_t current = 0;
              for (uint32_t logical : order) {
                current = llvm::alignTo(current, fieldAlignBits[logical]);
                offsets[logical] = baseBits + current;
                current += fieldSizeBits[logical];
              }
              return offsets;
            };

            if (recAttr.getIsVariant()) {
              // A variant lays out as a tag plus a payload area large enough
              // for any case. MLIR's `DICompositeTypeAttr` cannot express a
              // discriminated `DW_TAG_variant_part`, so the cases are modelled
              // as an overlapping union carried in a `payload` member next to
              // the `tag`; `fixupVariantDebugInfo` rewrites that into the real
              // variant_part after translation.
              //
              // The encoding matches rustc's — the shape debuggers are
              // actually tested against: the DISCRIMINANT SITS AT OFFSET 0 of
              // the described composite, each case is a struct spanning the
              // whole composite with its fields at composite-relative
              // offsets, and every case member is at offset 0. Anything else
              // is valid DWARF that lldb misreads: its variant parser drops
              // the discriminant's own member location (the value is even
              // misapplied as a bitfield width), so a tag anywhere but the
              // composite's start decodes garbage.
              //
              // A value variant already starts at its tag. A fused-header
              // variant (`{i32 count, i32 tag, payload}`) does not — so its
              // composite describes the TAG-FIRST VIEW of the box, base at
              // the tag (box + 4): the variable-side `DIExpression` and the
              // member-side box wrapper (see boxedExpr / memberType) both
              // present the box from that view, and gdb reads the same
              // standard DWARF.
              auto recordTy = llvm::dyn_cast_if_present<RecordType>(
                  recAttr.getUnderlyingType());

              // Pass 1: translate every case's fields; the payload area's
              // alignment (needed for its offset) is the max field alignment.
              struct CaseField {
                mlir::StringAttr name;
                mlir::LLVM::DITypeAttr type;
                uint64_t sizeBits;
                uint64_t alignBits;
              };
              struct CaseInfo {
                mlir::StringAttr name;
                RecordType record; // the arm's record type; may be null
                llvm::SmallVector<CaseField> fields;
              };
              llvm::SmallVector<CaseInfo> caseInfos;
              uint64_t payloadAlignBytes = 1;
              for (auto element : recAttr.getMembers()) {
                auto memberAttr = llvm::dyn_cast<DBGRecordMemberAttr>(element);
                if (!memberAttr)
                  return nullptr;
                CaseInfo info{memberAttr.getName(), {}, {}};
                if (auto caseRec = llvm::dyn_cast<DBGRecordTypeAttr>(
                        memberAttr.getTypeAttr())) {
                  info.record = llvm::dyn_cast_if_present<RecordType>(
                      caseRec.getUnderlyingType());
                  for (auto fieldElem : caseRec.getMembers()) {
                    auto fieldAttr =
                        llvm::dyn_cast<DBGRecordMemberAttr>(fieldElem);
                    if (!fieldAttr)
                      return nullptr;
                    auto fieldInfo = memberType(fieldAttr.getTypeAttr());
                    if (!fieldInfo)
                      return nullptr;
                    auto [fieldTy, fieldBits, fieldAlignBits] = *fieldInfo;
                    payloadAlignBytes =
                        std::max(payloadAlignBytes, fieldAlignBits / 8);
                    info.fields.push_back({fieldAttr.getName(), fieldTy,
                                           fieldBits, fieldAlignBits});
                  }
                } else {
                  // Not a record payload: model it as the case's single field.
                  auto fieldInfo = memberType(memberAttr.getTypeAttr());
                  if (!fieldInfo)
                    return nullptr;
                  auto [fieldTy, fieldBits, fieldAlignBits] = *fieldInfo;
                  payloadAlignBytes =
                      std::max(payloadAlignBytes, fieldAlignBits / 8);
                  info.fields.push_back({mlir::StringAttr::get(ctx, "f0"),
                                         fieldTy, fieldBits, fieldAlignBits});
                }
                caseInfos.push_back(std::move(info));
              }

              // Mirror the converted layout exactly (see TypeConverter): a
              // fused-header variant is `{i32 count-slot, i32 tag, payload}`
              // — its view starts at the tag, 4 bytes in — and a value
              // variant `{minimal-width tag, payload}` (tag at 0, payload at
              // its natural alignment past the tag). Every offset below is
              // view-relative.
              mlir::Type tagIntTy = recordTy
                                        ? mlir::Type(recordTy.getTagType())
                                        : mlir::Type(mlir::IndexType::get(ctx));
              uint64_t tagSizeBits = dataLayout.getTypeSizeInBits(tagIntTy);
              uint64_t tagSizeBytes = dataLayout.getTypeSize(tagIntTy);
              bool fusedHeader = recordTy && recordTy.hasFusedHeader();
              uint64_t viewShiftBytes = fusedHeader ? 4 : 0;
              uint64_t payloadOffsetBytes =
                  llvm::alignTo(fusedHeader ? 8 : tagSizeBytes,
                                payloadAlignBytes) -
                  viewShiftBytes;
              uint64_t viewSizeBits = sizeInBits - viewShiftBytes * 8;
              auto tagTy = mlir::LLVM::DIBasicTypeAttr::get(
                  ctx, llvm::dwarf::DW_TAG_base_type,
                  mlir::StringAttr::get(ctx, "<tag>"), tagSizeBits,
                  llvm::dwarf::DW_ATE_unsigned);
              auto tagMember = mlir::LLVM::DIDerivedTypeAttr::get(
                  ctx, llvm::dwarf::DW_TAG_member,
                  mlir::StringAttr::get(ctx, "tag"), /*file=*/nullptr,
                  /*line=*/0, /*scope=*/nullptr, tagTy, tagSizeBits,
                  tagSizeBytes * 8, /*offsetInBits=*/0,
                  /*address space=*/std::nullopt,
                  /*flags=*/mlir::LLVM::DIFlags::Zero, /*extraData=*/nullptr);

              // Pass 2: build each view-size case struct with view-relative
              // field offsets (packed order within the arm), and the
              // overlapping union of the cases.
              llvm::SmallVector<mlir::LLVM::DINodeAttr> cases;
              for (auto &info : caseInfos) {
                llvm::SmallVector<uint64_t> fieldSizes, fieldAligns;
                for (auto &field : info.fields) {
                  fieldSizes.push_back(field.sizeBits);
                  fieldAligns.push_back(field.alignBits);
                }
                auto offsets =
                    physicalOffsets(info.record, fieldSizes, fieldAligns,
                                    payloadOffsetBytes * 8);
                llvm::SmallVector<mlir::LLVM::DINodeAttr> fields;
                for (auto [field, offset] : llvm::zip(info.fields, offsets))
                  fields.push_back(mlir::LLVM::DIDerivedTypeAttr::get(
                      ctx, llvm::dwarf::DW_TAG_member, field.name,
                      /*file=*/nullptr, /*line=*/0, /*scope=*/nullptr,
                      field.type, field.sizeBits, field.alignBits, offset,
                      /*address space=*/std::nullopt,
                      /*flags=*/mlir::LLVM::DIFlags::Zero,
                      /*extraData=*/nullptr));
                auto caseComposite =
                    makeComposite(llvm::dwarf::DW_TAG_structure_type, info.name,
                                  viewSizeBits, alignInBits, fields);
                cases.push_back(mlir::LLVM::DIDerivedTypeAttr::get(
                    ctx, llvm::dwarf::DW_TAG_member, info.name,
                    /*file=*/nullptr, /*line=*/0, /*scope=*/nullptr,
                    caseComposite, viewSizeBits, alignInBits,
                    /*offsetInBits=*/0, /*address space=*/std::nullopt,
                    /*flags=*/mlir::LLVM::DIFlags::Zero,
                    /*extraData=*/nullptr));
              }
              auto payloadUnion =
                  makeComposite(llvm::dwarf::DW_TAG_union_type,
                                mlir::StringAttr::get(ctx, ""), viewSizeBits,
                                payloadAlignBytes * 8, cases);
              auto payloadMember = mlir::LLVM::DIDerivedTypeAttr::get(
                  ctx, llvm::dwarf::DW_TAG_member,
                  mlir::StringAttr::get(ctx, "payload"), /*file=*/nullptr,
                  /*line=*/0, /*scope=*/nullptr, payloadUnion, viewSizeBits,
                  payloadAlignBytes * 8,
                  /*offsetInBits=*/0, /*address space=*/std::nullopt,
                  /*flags=*/mlir::LLVM::DIFlags::Zero,
                  /*extraData=*/nullptr);
              llvm::SmallVector<mlir::LLVM::DINodeAttr> members = {
                  tagMember, payloadMember};
              auto composite =
                  makeComposite(llvm::dwarf::DW_TAG_structure_type, name,
                                viewSizeBits, alignInBits, members);
              return record.resolve(composite);
            }

            // A compound record: translate the fields, then place them at
            // their *packed* physical offsets (declaration order only breaks
            // ties — see physicalOffsets above).
            auto recordTy = llvm::dyn_cast_if_present<RecordType>(
                recAttr.getUnderlyingType());
            struct FieldInfo {
              mlir::StringAttr name;
              mlir::LLVM::DITypeAttr type;
              uint64_t sizeBits;
              uint64_t alignBits;
            };
            llvm::SmallVector<FieldInfo> fields;
            for (auto element : recAttr.getMembers()) {
              auto memberAttr = llvm::dyn_cast<DBGRecordMemberAttr>(element);
              if (!memberAttr)
                return nullptr;
              auto info = memberType(memberAttr.getTypeAttr());
              if (!info)
                return nullptr;
              auto [memberTy, memberSizeBits, memberAlignBits] = *info;
              fields.push_back({memberAttr.getName(), memberTy, memberSizeBits,
                                memberAlignBits});
            }
            llvm::SmallVector<uint64_t> fieldSizes, fieldAligns;
            for (auto &field : fields) {
              fieldSizes.push_back(field.sizeBits);
              fieldAligns.push_back(field.alignBits);
            }
            auto offsets =
                physicalOffsets(recordTy, fieldSizes, fieldAligns, /*base*/ 0);
            llvm::SmallVector<mlir::LLVM::DINodeAttr> members;
            for (auto [field, offset] : llvm::zip(fields, offsets))
              members.push_back(mlir::LLVM::DIDerivedTypeAttr::get(
                  moduleOp->getContext(), llvm::dwarf::DW_TAG_member,
                  field.name, /*file=*/nullptr, /*line=*/0, /*scope=*/nullptr,
                  field.type, field.sizeBits, field.alignBits, offset,
                  /*address space=*/std::nullopt,
                  /*flags=*/mlir::LLVM::DIFlags::Zero, /*extraData=*/nullptr));
            auto composite = makeComposite(llvm::dwarf::DW_TAG_class_type, name,
                                           sizeInBits, alignInBits, members);
            return record.resolve(composite);
          })
          // A boxed value is presented as its payload composite; the pointer is
          // dereferenced (and the header skipped) by the `dbg.declare`'s
          // `DIExpression`, built where the variable is declared.
          .template Case<DBGBoxedTypeAttr>(
              [&](DBGBoxedTypeAttr boxed) -> mlir::Attribute {
                return translateDBGAttrToLLVM<mlir::LLVM::DITypeAttr>(
                    moduleOp, boxed.getDbgType(), diFile, diCU, funcScope, loc,
                    types);
              })
          .template Case<DBGLocalVarAttr>(
              [&](DBGLocalVarAttr localVarAttr) -> mlir::Attribute {
                auto underlyingTy =
                    getUnderlyingTypeFromDbgAttr(localVarAttr.getDbgType());
                auto varType = translateDBGAttrToLLVM<mlir::LLVM::DITypeAttr>(
                    moduleOp, localVarAttr.getDbgType(), diFile, diCU,
                    funcScope, loc, types);
                if (!varType)
                  return nullptr;
                auto scope = funcScope ? funcScope : diFile;
                auto alignInBits =
                    dataLayout.getTypeABIAlignment(underlyingTy) * 8;
                // Extract line/column from the operation's location
                // Note: 5th parameter is 'arg' (argument number), not column.
                // For local variables (not function parameters), arg should be
                // 0.
                auto [line, col] = extractLineCol(loc);
                (void)col; // Column is not used in DILocalVariable
                return mlir::LLVM::DILocalVariableAttr::get(
                    moduleOp.getContext(), scope, localVarAttr.getVarName(),
                    diFile, line, /*arg=*/0, alignInBits, varType,
                    mlir::LLVM::DIFlags::Zero);
              })
          .template Case<DBGFuncArgAttr>(
              [&](DBGFuncArgAttr funcArgAttr) -> mlir::Attribute {
                auto underlyingTy =
                    getUnderlyingTypeFromDbgAttr(funcArgAttr.getDbgType());
                auto varType = translateDBGAttrToLLVM<mlir::LLVM::DITypeAttr>(
                    moduleOp, funcArgAttr.getDbgType(), diFile, diCU, funcScope,
                    loc, types);
                if (!varType)
                  return nullptr;
                auto scope = funcScope ? funcScope : diFile;
                auto alignInBits =
                    dataLayout.getTypeABIAlignment(underlyingTy) * 8;
                // For function arguments, use the 1-based arg index
                auto [line, col] = extractLineCol(loc);
                (void)col;
                return mlir::LLVM::DILocalVariableAttr::get(
                    moduleOp.getContext(), scope, funcArgAttr.getArgName(),
                    diFile, line, funcArgAttr.getArgIndex(), alignInBits,
                    varType, mlir::LLVM::DIFlags::Zero);
              })
          .Default([](auto attr) { return attr; }));
}

// If `dbgType` describes a boxed (`[shared]`) value, return the `DIExpression`
// that reaches the payload from the slot holding the `rc` pointer: dereference
// the pointer, then skip the box header. Otherwise an empty expression.
mlir::LLVM::DIExpressionAttr boxedExpr(const mlir::DataLayout &dataLayout,
                                       mlir::Attribute dbgType) {
  auto boxed = llvm::dyn_cast_if_present<DBGBoxedTypeAttr>(dbgType);
  if (!boxed)
    return {};
  auto payloadTy = getUnderlyingTypeFromDbgAttr(boxed.getDbgType());
  if (!payloadTy)
    return {};
  auto *context = boxed.getContext();
  // Dereference the rc pointer, then skip to the data the payload composite
  // describes: past the box header (one ref-count word shared, three words
  // regional), or to the tag-first view (record + 4) for a fused-header
  // variant. See boxedViewOffset.
  uint64_t offset = boxedViewOffset(dataLayout, context, boxed, payloadTy);
  llvm::SmallVector<mlir::LLVM::DIExpressionElemAttr, 2> elems = {
      mlir::LLVM::DIExpressionElemAttr::get(context, llvm::dwarf::DW_OP_deref,
                                            {})};
  if (offset != 0)
    elems.push_back(mlir::LLVM::DIExpressionElemAttr::get(
        context, llvm::dwarf::DW_OP_plus_uconst, {offset}));
  return mlir::LLVM::DIExpressionAttr::get(context, elems);
}

// Calls `visit` with each variable that `loc` describes and the location of its
// declaration. When the inliner copies an op, it puts the location of the op on
// the callee side of a call site. The declarations then get this call site.
void forEachVariable(
    mlir::Location loc,
    llvm::function_ref<void(mlir::Attribute, mlir::Location)> visit) {
  if (auto site = llvm::dyn_cast<mlir::CallSiteLoc>(loc)) {
    forEachVariable(site.getCallee(), [&](mlir::Attribute variable,
                                          mlir::Location declaration) {
      visit(variable, mlir::CallSiteLoc::get(declaration, site.getCaller()));
    });
    return;
  }
  mlir::FusedLoc tag = getVariableTag(loc);
  if (!tag)
    return;
  for (mlir::Location child : tag.getLocations()) {
    if (auto declaration = llvm::dyn_cast<mlir::NameLoc>(child))
      visit(tag.getMetadata(), declaration.getChildLoc());
    else
      forEachVariable(child, visit);
  }
}

// Lowers the source locations and the variables of one module to LLVM debug
// info.
class DebugInfoLowering {
public:
  DebugInfoLowering(mlir::ModuleOp moduleOp, mlir::LLVM::DIFileAttr file)
      : moduleOp(moduleOp), context(moduleOp.getContext()), file(file),
        // Reussir is a Rust-like language (sum types, `_R…` mangling). Tagging
        // the compile unit as Rust is both more accurate and what makes
        // debuggers expose the `DW_TAG_variant_part` an enum lowers to (see
        // `fixupVariantDebugInfo`): under a C/C++ language they ignore variant
        // parts entirely.
        unit(mlir::LLVM::DICompileUnitAttr::get(
            mlir::DistinctAttr::create(mlir::UnitAttr::get(context)),
            llvm::dwarf::DW_LANG_Rust, file,
            mlir::StringAttr::get(context, "reussir"), true,
            mlir::LLVM::DIEmissionKind::Full)),
        types(moduleOp), builder(context) {}

  // Gives each function its subprogram, then lowers the bodies. A body can
  // refer to the subprogram of a function that comes later.
  void run() {
    moduleOp->walk(
        [&](mlir::LLVM::LLVMFuncOp funcOp) { lowerSubprogram(funcOp); });
    moduleOp->walk([&](mlir::LLVM::LLVMFuncOp funcOp) { lowerBody(funcOp); });
  }

private:
  // One source variable of a value.
  struct Variable {
    mlir::Location declaration;
    mlir::LLVM::DILocalVariableAttr info;
    mlir::LLVM::DIExpressionAttr expr;
  };

  // The variables of one value. The store to their stack slot is at `loc`.
  struct DescribedValue {
    mlir::Value value;
    mlir::Location loc;
    llvm::SmallVector<Variable, 1> variables;
  };

  mlir::LLVM::DIFileAttr fileOf(mlir::FileLineColRange position) const {
    llvm::StringRef name =
        position ? position.getFilename().getValue() : llvm::StringRef();
    if (name.empty())
      return file;
    return mlir::LLVM::DIFileAttr::get(context, llvm::sys::path::filename(name),
                                       llvm::sys::path::parent_path(name));
  }

  // The conventional line-0 ("no source line") location.
  mlir::Location artificialLoc(mlir::LLVM::DIFileAttr diFile) const {
    return mlir::FileLineColLoc::get(context, diFile.getName().getValue(),
                                     /*line=*/0, /*column=*/0);
  }

  mlir::LLVM::DISubprogramAttr makeSubprogram(DBGSubprogramAttr attr,
                                              mlir::StringAttr linkageName,
                                              mlir::FileLineColRange position) {
    mlir::LLVM::DIFileAttr diFile = fileOf(position);
    for (mlir::Attribute param : attr.getTypeParams())
      if (!translateDBGAttrToLLVM<mlir::LLVM::DITypeAttr>(
              moduleOp, param, diFile, unit, nullptr,
              mlir::UnknownLoc::get(context), types))
        return {};
    auto distinct = [&] {
      return mlir::DistinctAttr::create(mlir::UnitAttr::get(context));
    };
    // TODO: function type is not emitted now
    auto emptyRoutine = mlir::LLVM::DISubroutineTypeAttr::get(context, {});
    unsigned line = position ? position.getStartLine() : 0;
    return mlir::LLVM::DISubprogramAttr::get(
        context, distinct(), /*isRecSelf=*/false, distinct(), unit, diFile,
        attr.getRawName(), linkageName, diFile, line, /*scopeLine=*/line,
        mlir::LLVM::DISubprogramFlags::Definition, emptyRoutine, {}, {});
  }

  // The subprogram's own file: a multi-file translation unit stamps each
  // function's location with its declaration file, which may not be the
  // compile unit's (the module attribute names the crate root). The
  // module-level file remains the fallback for a function whose location
  // carries no file (e.g. re-ingested IR with missing sources).
  void lowerSubprogram(mlir::LLVM::LLVMFuncOp funcOp) {
    auto fused = llvm::dyn_cast<mlir::FusedLocWith<DBGSubprogramAttr>>(
        mlir::Location(funcOp.getLoc()));
    if (!fused)
      return;
    DBGSubprogramAttr attr = fused.getMetadata();
    mlir::LLVM::DISubprogramAttr subprogram =
        makeSubprogram(attr, funcOp.getSymNameAttr(),
                       fused.findInstanceOf<mlir::FileLineColRange>());
    if (!subprogram)
      return;
    funcOp->setLoc(
        mlir::FusedLoc::get(context, fused.getLocations(), subprogram));
    // A copy of a function has the location of the original, but its own name.
    if (attr.getRawName() == funcOp.getSymNameAttr())
      subprograms.try_emplace(attr, subprogram);
  }

  // The subprogram of a function whose code is in the body of another one. The
  // function itself can be absent from the module.
  mlir::LLVM::DISubprogramAttr calleeSubprogram(DBGSubprogramAttr attr) {
    auto [it, inserted] = subprograms.try_emplace(attr);
    if (inserted)
      it->second =
          makeSubprogram(attr, attr.getRawName(), attr.getDeclaration());
    return it->second;
  }

  // Lowers a location in the body of `function`. The code of a callee in this
  // body has a call-site location, and each function on the way names itself in
  // the metadata of a fused location. `function` is null for the callee side
  // of a call site.
  //
  // LLVM takes the file of a location from its scope. Thus the callee gets the
  // subprogram of its function. The caller gets its scope too: without one,
  // MLIR gives it the scope of the variable that a `dbg.declare` declares, and
  // LLVM drops the variable.
  //
  // LLVM requires a location on each call that it can inline, and on the caller
  // side of each call site. Code with no source position is at line 0 of its
  // function.
  mlir::Location lower(mlir::Location loc,
                       mlir::LLVM::DISubprogramAttr function) {
    loc = withoutVariables(loc);
    if (auto site = llvm::dyn_cast<mlir::CallSiteLoc>(loc)) {
      mlir::Location callee = lower(site.getCallee(), {});
      mlir::Location caller = lower(site.getCaller(), function);
      if (function && !llvm::isa<mlir::CallSiteLoc>(caller))
        caller = mlir::FusedLoc::get(context, {caller}, function);
      return mlir::CallSiteLoc::get(callee, caller);
    }
    mlir::LLVM::DISubprogramAttr scope = function;
    auto scoped = llvm::dyn_cast<mlir::FusedLocWith<DBGSubprogramAttr>>(loc);
    if (scoped) {
      if (!scope)
        scope = calleeSubprogram(scoped.getMetadata());
      loc = mlir::FusedLoc::get(context, scoped.getLocations());
    }
    if (scope && llvm::isa<mlir::UnknownLoc>(loc))
      loc = artificialLoc(scope.getFile());
    return scoped && scope ? mlir::FusedLoc::get(context, {loc}, scope) : loc;
  }

  // The subprogram that a lowered location in the body of `function` is in.
  static mlir::LLVM::DISubprogramAttr
  scopeOf(mlir::Location loc, mlir::LLVM::DISubprogramAttr function) {
    if (!llvm::isa<mlir::CallSiteLoc>(loc))
      return function;
    while (auto site = llvm::dyn_cast<mlir::CallSiteLoc>(loc))
      loc = site.getCallee();
    auto callee =
        llvm::dyn_cast<mlir::FusedLocWith<mlir::LLVM::DISubprogramAttr>>(loc);
    return callee ? callee.getMetadata() : mlir::LLVM::DISubprogramAttr();
  }

  // Translates a `DBGLocalVar` or a `DBGFuncArg` whose declaration is at the
  // lowered location `declaration`.
  std::optional<Variable> makeVariable(mlir::Attribute attr,
                                       mlir::Location declaration,
                                       mlir::LLVM::DISubprogramAttr function) {
    mlir::LLVM::DISubprogramAttr scope = scopeOf(declaration, function);
    if (!scope)
      return std::nullopt;
    auto info = translateDBGAttrToLLVM<mlir::LLVM::DILocalVariableAttr>(
        moduleOp, attr, scope.getFile(), unit, scope, declaration, types);
    if (!info)
      return std::nullopt;
    mlir::Attribute dbgType =
        llvm::TypeSwitch<mlir::Attribute, mlir::Attribute>(attr)
            .Case<DBGLocalVarAttr, DBGFuncArgAttr>(
                [](auto var) { return var.getDbgType(); });
    return Variable{declaration, info,
                    boxedExpr(types.getDataLayout(), dbgType)};
  }

  // Spill a value to a stack slot at the builder's insertion point and describe
  // the slot with `dbg.declare`. A stack slot is a stable location: a
  // `dbg.value` on an SSA value goes stale once its registers are reused, so
  // the debugger would read garbage. The slot is in the entry block, at the
  // location `prologue`. In a loop, each iteration would allocate a new one.
  void spillAndDeclare(mlir::LLVM::LLVMFuncOp funcOp, mlir::Location prologue,
                       const DescribedValue &described) {
    mlir::Value slot;
    {
      mlir::OpBuilder::InsertionGuard guard(builder);
      builder.setInsertionPointToStart(&funcOp.getBody().front());
      auto one = mlir::LLVM::ConstantOp::create(builder, prologue,
                                                builder.getI32Type(),
                                                builder.getI32IntegerAttr(1));
      slot = mlir::LLVM::AllocaOp::create(
          builder, prologue, mlir::LLVM::LLVMPointerType::get(context),
          described.value.getType(), one);
    }
    mlir::LLVM::StoreOp::create(builder, described.loc, described.value, slot);
    for (const Variable &variable : described.variables)
      mlir::LLVM::DbgDeclareOp::create(builder, variable.declaration, slot,
                                       variable.info, variable.expr);
  }

  // Describes the parameters of `funcOp` itself. The spill is emitted at a
  // line-0 (prologue) location so it is covered by the function prologue: a
  // debugger setting a breakpoint on the function skips to the first body
  // statement, by which point the argument has been stored and is inspectable.
  void declareParameters(mlir::LLVM::LLVMFuncOp funcOp, mlir::Location prologue,
                         mlir::LLVM::DISubprogramAttr function) {
    auto params =
        funcOp->getAttrOfType<mlir::ArrayAttr>("reussir.dbg_func_args");
    if (!params)
      return;
    funcOp->removeAttr("reussir.dbg_func_args");
    // `dbg_func_args` describes the SOURCE parameters, with a unit attribute
    // for each one that has no debug type. The lowered function may take
    // leading implicit arguments in front of them — a `regional` function
    // receives the region it allocates into as its first argument. Bind each
    // debug attr to the corresponding trailing argument, or a regional fn's
    // first source parameter gets described as the region pointer.
    size_t implicitLeadingArgs = funcOp.getNumArguments() >= params.size()
                                     ? funcOp.getNumArguments() - params.size()
                                     : 0;
    for (auto [idx, param] : llvm::enumerate(params)) {
      if (!llvm::isa<DBGFuncArgAttr>(param) ||
          idx + implicitLeadingArgs >= funcOp.getNumArguments())
        continue;
      auto variable = makeVariable(param, funcOp.getLoc(), function);
      if (!variable)
        continue;
      variable->declaration = prologue;
      builder.setInsertionPointToStart(&funcOp.getBody().front());
      spillAndDeclare(funcOp, prologue,
                      {funcOp.getArgument(idx + implicitLeadingArgs),
                       prologue,
                       {*variable}});
    }
  }

  void lowerBody(mlir::LLVM::LLVMFuncOp funcOp) {
    auto fused =
        llvm::dyn_cast<mlir::FusedLocWith<mlir::LLVM::DISubprogramAttr>>(
            mlir::Location(funcOp.getLoc()));
    if (!fused || funcOp.isExternal())
      return;
    mlir::LLVM::DISubprogramAttr function = fused.getMetadata();

    // Codegen tags the op or the block argument that defines a variable (see
    // `getVariableTag`). Conversion copies the location of an op onto every op
    // it expands the definition into, so to describe the variable just once we
    // pick the op whose result *escapes* the tagged group — i.e. is used by an
    // op that does not have the same location; that is the value the rest of
    // the program sees.
    llvm::SmallVector<DescribedValue> values;
    llvm::DenseSet<std::pair<mlir::Attribute, mlir::Attribute>> declared;
    auto describe = [&](mlir::Value value, mlir::Location loc) {
      DescribedValue described{value, lower(loc, function), {}};
      forEachVariable(loc, [&](mlir::Attribute attr, mlir::Location at) {
        if (!declared.insert({attr, at}).second)
          return;
        if (auto variable = makeVariable(attr, lower(at, function), function))
          described.variables.push_back(*variable);
      });
      if (!described.variables.empty())
        values.push_back(std::move(described));
    };
    // A parameter of `funcOp` can be the argument of a call that is replaced by
    // the body of its callee. It has a value even if this body does not use it.
    funcOp->walk([&](mlir::Block *block) {
      for (mlir::BlockArgument arg : block->getArguments())
        if (block->isEntryBlock() || !arg.use_empty())
          describe(arg, arg.getLoc());
      for (mlir::Operation &op : *block)
        if (op.getNumResults() == 1 &&
            llvm::any_of(op.getUsers(), [&](mlir::Operation *user) {
              return user->getLoc() != op.getLoc();
            }))
          describe(op.getResult(0), op.getLoc());
    });

    // Once the function carries a `DISubprogram`, LLVM requires every inlinable
    // call in its body to carry a debug location. Ops built from span-less
    // synthetic MIR still sit at `UnknownLoc` here — the FFI comparison-bridge
    // adapters (`synthesize_eq_bridge` and friends build their whole bodies
    // with `synth_node`) and stray materialized constants; ops lowered from
    // source always carry their span. `lower` puts those location-less ops at
    // line 0, the same convention the argument spills use for the prologue.
    funcOp->walk([&](mlir::Block *block) {
      for (mlir::BlockArgument arg : block->getArguments())
        arg.setLoc(lower(arg.getLoc(), function));
      for (mlir::Operation &op : *block)
        op.setLoc(lower(op.getLoc(), function));
    });

    mlir::Location prologue = artificialLoc(function.getFile());
    for (const DescribedValue &described : values) {
      builder.setInsertionPointAfterValue(described.value);
      spillAndDeclare(funcOp, prologue, described);
    }
    declareParameters(funcOp, prologue, function);
  }

  mlir::ModuleOp moduleOp;
  mlir::MLIRContext *context;
  mlir::LLVM::DIFileAttr file;
  mlir::LLVM::DICompileUnitAttr unit;
  DebugTypeCache types;
  mlir::OpBuilder builder;
  // The subprogram of each function whose code can be in another function.
  llvm::DenseMap<DBGSubprogramAttr, mlir::LLVM::DISubprogramAttr> subprograms;
};
} // namespace

void lowerFusedDBGAttributeInLocations(mlir::ModuleOp moduleOp) {
  auto context = moduleOp.getContext();
  auto fileBasename = mlir::dyn_cast_if_present<mlir::StringAttr>(
      moduleOp->getAttr("reussir.dbg.file_basename"));
  auto fileDirectory = mlir::dyn_cast_if_present<mlir::StringAttr>(
      moduleOp->getAttr("reussir.dbg.file_directory"));
  if (!fileBasename || !fileDirectory)
    return;
  DebugInfoLowering(moduleOp, mlir::LLVM::DIFileAttr::get(context, fileBasename,
                                                          fileDirectory))
      .run();
}

namespace {
// Runs the fused-debug-info → LLVM DI conversion as a standalone pass. It must
// be scheduled after `convert-to-llvm`, when functions are `llvm.func`
// (carrying the fused subprogram location and `reussir.dbg_func_args` the
// conversion preserves): a function's debug info only survives LLVM-IR
// translation once its `llvm.func` has a `DISubprogram`.
struct DebugInfoConversionPass
    : public impl::ReussirDebugInfoConversionPassBase<DebugInfoConversionPass> {
  using Base::Base;
  void runOnOperation() override {
    lowerFusedDBGAttributeInLocations(getOperation());
  }
};
} // namespace
} // namespace reussir
