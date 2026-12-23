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
/// This file defines the Reussir dialect attributes.
///
//===----------------------------------------------------------------------===//

#ifndef REUSSIR_IR_REUSSIRATTRS_TD
#define REUSSIR_IR_REUSSIRATTRS_TD

include "Reussir/IR/ReussirDialect.td"
include "mlir/IR/EnumAttr.td"

class ReussirAttr<string name, string attrMnemonic, list<Trait> traits = [],
                  string baseCppClass = "::mlir::Attribute">
    : AttrDef<ReussirDialect, name, traits, baseCppClass> {
  let mnemonic = attrMnemonic;
}

def WorklistRole : I32EnumAttr<"WorklistRole", "worklist helper role", [
    I32EnumAttrCase<"Walk", 0, "walk">,
    I32EnumAttrCase<"Entry", 1, "entry">,
    I32EnumAttrCase<"Release", 2, "release">,
    I32EnumAttrCase<"Array", 3, "array">,
    I32EnumAttrCase<"Free", 4, "free">]> {
  let cppNamespace = "::reussir";
  let genSpecializedAttr = 0;
}
def WorklistDirection : I32EnumAttr<"WorklistDirection", "drop direction", [
    I32EnumAttrCase<"Forward", 0, "forward">,
    I32EnumAttrCase<"Backward", 1, "backward">]> {
  let cppNamespace = "::reussir";
  let genSpecializedAttr = 0;
}
def Reussir_WorklistRole : ReussirAttr<"WorklistRole", "worklist_role"> {
  let summary = "Role and destruction order of a generated worklist helper";
  let description = [{
    Identifies a generated helper's purpose and member destruction order.
    The helper builder also matches argument type and arity before reuse.
    For example, `#reussir.worklist_role<walk, forward>` identifies a forward
    payload walk; `#reussir.worklist_role<release, backward>` identifies a
    backward box release. Entry helpers establish a scope, array helpers
    resume element cleanup, and free helpers release an allocation.
  }];
  let parameters = (ins EnumParameter<WorklistRole>:$role,
                        EnumParameter<WorklistDirection>:$direction);
  let assemblyFormat = "`<` $role `,` $direction `>`";
}

//===----------------------------------------------------------------------===//
// Array target metadata
//===----------------------------------------------------------------------===//
def Reussir_Target : ReussirAttr<"Target", "target"> {
  let summary = "Array placement metadata for IFRT interoperability";
  let description = [{
    Carries the metadata of an IFRT array beyond its shape and element type.
    Devices are ordered logical IDs within a program's device assignment, not
    physical device IDs. Sharding is kept as an attribute so upstream sharding
    representations can be preserved without an IFRT dependency in Reussir IR.
    An absent sharding leaves it unspecified.

    An absent memory kind selects device-default memory. Layout preserves IFRT's
    distinction between absent (inherited), "default", "auto", and an explicit
    XLA layout string. This attribute only carries metadata; applying it to an
    array and checking shape/device compatibility belong to its eventual users.
  }];
  let parameters = (ins
    "::mlir::DenseI32ArrayAttr":$devices,
    OptionalParameter<"::mlir::Attribute">:$sharding,
    OptionalParameter<"::mlir::StringAttr">:$memory_kind,
    OptionalParameter<"::mlir::StringAttr">:$layout);
  let assemblyFormat = [{ `<` struct(params) `>` }];
}

//===----------------------------------------------------------------------===//
// Borrowed parameters
//===----------------------------------------------------------------------===//
def Reussir_Borrowed : ReussirAttr<"Borrowed", "borrowed"> {
  let summary = "a parameter its function receives borrowed";
  let description = [{
    On a `func.func` argument, under its own name
    (`reussir.borrowed = #reussir.borrowed`), it marks a shared `!reussir.rc`
    parameter that the function receives without a reference of its own: the
    function never releases it, and the caller keeps the object alive for the
    whole call. Every other counted parameter is owned.

    It belongs on compiler-made private functions only, so external callers
    keep passing parameters owned: the dialect accepts it only on a shared
    `!reussir.rc` argument of a non-public function with a body. Whether the
    body really treats the parameter as borrowed is a property of the code
    that made it, not something the IR can check. Lowering to LLVM drops it.
  }];
}

//===----------------------------------------------------------------------===//
// Atomicity Attributes
//===----------------------------------------------------------------------===//
def AK_Normal : I32EnumAttrCase<"normal", 0>;
def AK_Atomic : I32EnumAttrCase<"atomic", 1>;
def AtomicKind
    : I32EnumAttr<"AtomicKind", "atomic kind", [AK_Normal, AK_Atomic]> {
  let cppNamespace = "::reussir";
}

//===----------------------------------------------------------------------===//
// Cell storage kind
//===----------------------------------------------------------------------===//
// A single enum deliberately models these as alternatives. In particular,
// `exclusive` and `atomic` are storage strategies, not independent flags.
//
// `mutex`, `flatlock`, and `rwlock` wrap the payload in a synchronization
// primitive from the `sync` dialect (mlir-sync): a mutex, a flat-combining
// lock, and a reader-writer lock respectively. Like `atomic`, they only exist
// to be shared across threads, so they carry the same requirement of living in
// an atomic shared RC box.
def CK_Plain : I32EnumAttrCase<"plain", 0>;
def CK_Exclusive : I32EnumAttrCase<"exclusive", 1>;
def CK_Atomic : I32EnumAttrCase<"atomic", 2>;
def CK_Mutex : I32EnumAttrCase<"mutex", 3>;
def CK_Flatlock : I32EnumAttrCase<"flatlock", 4>;
def CK_Rwlock : I32EnumAttrCase<"rwlock", 5>;
def CellKind
    : I32EnumAttr<"CellKind", "cell storage kind",
                  [CK_Plain, CK_Exclusive, CK_Atomic, CK_Mutex, CK_Flatlock,
                   CK_Rwlock]> {
  let cppNamespace = "::reussir";
}

//===----------------------------------------------------------------------===//
// Capability Attributes
//===----------------------------------------------------------------------===//
def CAP_Default : I32EnumAttrCase<"unspecified", 0>;
def CAP_Value : I32EnumAttrCase<"value", 1>;
def CAP_Shared : I32EnumAttrCase<"shared", 2>;
def CAP_Flex : I32EnumAttrCase<"flex", 3>;
def CAP_Rigid : I32EnumAttrCase<"rigid", 4>;
// A mutable regional member reference; never a generic mutable memory slot.
def CAP_Field : I32EnumAttrCase<"field", 5>;
def CAP_Regional : I32EnumAttrCase<"regional", 6>;

def Capability : I32EnumAttr<"Capability", "capability",
                             [CAP_Default, CAP_Value, CAP_Shared, CAP_Flex,
                              CAP_Rigid, CAP_Field, CAP_Regional]> {
  let cppNamespace = "::reussir";
}

//===----------------------------------------------------------------------===//
// Record Kind Attributes
//===----------------------------------------------------------------------===//
def RK_Struct : I32EnumAttrCase<"compound", 0>;
def RK_Enum : I32EnumAttrCase<"variant", 1>;

def RecordKind
    : I32EnumAttr<"RecordKind", "record kind", [RK_Struct, RK_Enum]> {
  let cppNamespace = "::reussir";
}

//===----------------------------------------------------------------------===//
// LifeScope Attributes
//===----------------------------------------------------------------------===//
def LS_Global : I32EnumAttrCase<"global", 0>;
def LS_Local : I32EnumAttrCase<"local", 1>;

def LifeScope : I32EnumAttr<"LifeScope", "life scope", [LS_Global, LS_Local]> {
  let cppNamespace = "::reussir";
}

//===----------------------------------------------------------------------===//
// Trampoline Attributes
//===----------------------------------------------------------------------===//
def TD_Import : I32EnumAttrCase<"Import", 0, "import">;
def TD_Export : I32EnumAttrCase<"Export", 1, "export">;

def TrampolineDirection
    : I32EnumAttr<"TrampolineDirection",
                  "trampoline direction", [TD_Import, TD_Export]> {
  let cppNamespace = "::reussir";
}

//===----------------------------------------------------------------------===//
// Debug Attributes
//===----------------------------------------------------------------------===//
// Debug Types
//===----------------------------------------------------------------------===//
def Reussir_DBGIntType : ReussirAttr<"DBGIntType", "dbg_inttype"> {
  let description = "Debug integer type attribute";
  let parameters = (ins "::mlir::Type":$innerType, "bool":$isSigned,
      "::mlir::StringAttr":$dbgName);
  let assemblyFormat = [{
    `<` `signed` `:`  $isSigned `,` $innerType `,` `name` `:` $dbgName `>`
  }];
}
def Reussir_DBGFPType : ReussirAttr<"DBGFPType", "dbg_fptype"> {
  let description = "Debug floating point type attribute";
  let parameters = (ins "::mlir::Type":$innerType,
      "::mlir::StringAttr":$dbgName);
  let assemblyFormat = [{
    `<` $innerType `,` `name` `:` $dbgName `>`
  }];
}
def Reussir_DBGRecordMember
    : ReussirAttr<"DBGRecordMember", "dbg_record_member"> {
  let description = "Debug record type attribute";
  let parameters = (ins "::mlir::StringAttr":$name,
      "::mlir::Attribute":$typeAttr);
  let assemblyFormat = [{
    `<` `name` `:` $name `,` 
        `type` `:` $typeAttr
    `>`
  }];
}
def Reussir_DBGRecordType : ReussirAttr<"DBGRecordType", "dbg_recordtype"> {
  let description = "Debug record type attribute";
  let parameters = (ins "::mlir::ArrayAttr":$members, "bool":$isVariant,
      "::mlir::Type":$underlyingType, "::mlir::StringAttr":$dbgName);
  let assemblyFormat = [{
    `<` 
        `members` `:` $members `,`
        `is_variant` `:` $isVariant `,`
        `underlying_type` `:` $underlyingType `,`
        `dbg_name` `:` $dbgName
    `>`
  }];
}
def Reussir_DBGSubprogram : ReussirAttr<"DBGSubprogram", "dbg_subprogram"> {
  let summary = "Debug subprogram attribute";
  let description = [{
    The metadata of the fused location of a function. It is also the metadata
    of each location in the body of a function that is lowered at a call:

    ```
    callsite(fused<callee>[position] at fused<caller>[call position])
    ```

    The caller does not have the location of the callee, so `declaration`
    gives the position of the declaration.
  }];
  let parameters = (ins "::mlir::StringAttr":$rawName,
      "::mlir::ArrayAttr":$typeParams,
      OptionalParameter<"::mlir::FileLineColRange">:$declaration);
  let assemblyFormat = [{
    `<`
        `raw_name` `:` $rawName `,`
        `type_params` `:` $typeParams
        (`,` `declaration` `:` $declaration^)?
    `>`
  }];
}
// TODO: we need to handle boxed type and generate DI expressions later on
// For now, let's focus on basic types and unboxed record types
def Reussir_DBGLocalVar : ReussirAttr<"DBGLocalVar", "dbg_localvar"> {
  let description = "Debug local variable attribute";
  let parameters = (ins "::mlir::Attribute":$dbgType,
      "::mlir::StringAttr":$varName);
  let assemblyFormat = [{
    `<`
        `type` `:` $dbgType `,`
        `name` `:` $varName
    `>`
  }];
}
// A reference-counted (`[shared]`/`[regional]`) value: the variable is an `rc`
// pointer to a box `{ header, payload }`. `dbgType` describes the payload; the
// debug-info pass presents the variable as the payload, reached by
// dereferencing the pointer and skipping the box header (a `DW_OP_deref,
// DW_OP_plus_uconst` expression on the `dbg.declare`). The two box flavours
// have different header sizes — a shared box has a single ref-count word, a
// regional box a three-word `{ status, next, vtable }` header — so `regional`
// selects which to skip past. Once the `rc` is lowered to an opaque pointer the
// box type is unrecoverable, hence the flag is carried here.
def Reussir_DBGBoxedType : ReussirAttr<"DBGBoxedType", "dbg_boxedtype"> {
  let description = "Debug type for a reference-counted (boxed) value";
  let parameters = (ins "::mlir::Attribute":$dbgType, "bool":$regional);
  let assemblyFormat = [{ `<` $dbgType `,` `regional` `:` $regional `>` }];
}
def Reussir_DBGFuncArg : ReussirAttr<"DBGFuncArg", "dbg_func_arg"> {
  let description = "Debug function argument attribute";
  let parameters = (ins "::mlir::Attribute":$dbgType,
      "::mlir::StringAttr":$argName, "unsigned":$argIndex);
  let assemblyFormat = [{
    `<`
        `type` `:` $dbgType `,`
        `name` `:` $argName `,`
        `index` `:` $argIndex
    `>`
  }];
}

//===----------------------------------------------------------------------===//
// Source coverage attributes
//===----------------------------------------------------------------------===//
def CoverageRegionKind : I32EnumAttr<"CoverageRegionKind",
                                     "source coverage region kind", [
    I32EnumAttrCase<"Code", 0, "code">,
    I32EnumAttrCase<"Gap", 1, "gap">]> {
  let cppNamespace = "::reussir";
  let genSpecializedAttr = 0;
}

def Reussir_CoverageRegion : ReussirAttr<"CoverageRegion", "coverage_region"> {
  let summary = "Code or gap source coverage region";
  let description = [{
    Maps a `FileLineColRange` span to a single counter index. A `code` region
    sets line execution counts directly; a `gap` region sets the count only on
    lines with no other region starting on them.
  }];
  let parameters = (ins
    EnumParameter<CoverageRegionKind>:$kind,
    "uint32_t":$counter,
    "::mlir::FileLineColRange":$span);
  let assemblyFormat = "`<` $kind `,` $counter `,` $span `>`";
  let genVerifyDecl = 1;
}

def Reussir_CoverageBranch : ReussirAttr<"CoverageBranch", "coverage_branch"> {
  let summary = "Boolean condition branch coverage region";
  let description = [{
    Maps a condition `FileLineColRange` span to its true and false counter
    indices.
  }];
  let parameters = (ins
    "uint32_t":$trueCounter,
    "uint32_t":$falseCounter,
    "::mlir::FileLineColRange":$span);
  let assemblyFormat = "`<` $trueCounter `,` $falseCounter `,` $span `>`";
  let genVerifyDecl = 1;
}

def Reussir_CoverageMap : ReussirAttr<"CoverageMap", "coverage_map"> {
  let summary = "Function source coverage mapping";
  let description = [{
    Records the PGO name, 60-bit structural hash, counter count, and source
    regions (`#reussir.coverage_region` and `#reussir.coverage_branch`) of an
    instrumented function under the `reussir.coverage.map` attribute.
  }];
  let parameters = (ins
    "::mlir::StringAttr":$name,
    "uint64_t":$hash,
    "uint32_t":$counters,
    "::mlir::ArrayAttr":$regions);
  let assemblyFormat = [{
    `<`
      `name` `=` $name `,`
      `hash` `=` $hash `,`
      `counters` `=` $counters `,`
      `regions` `=` $regions
    `>`
  }];
  let genVerifyDecl = 1;
}
#endif // REUSSIR_IR_REUSSIRATTRS_TD
