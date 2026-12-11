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
/// This file defines the Reussir dialect operations.
///
//===----------------------------------------------------------------------===//

#ifndef REUSSIR_IR_REUSSIROPS_TD
#define REUSSIR_IR_REUSSIROPS_TD

include "mlir/IR/AttrTypeBase.td"
include "mlir/IR/OpBase.td"
include "mlir/IR/RegionKindInterface.td"
include "mlir/Dialect/Arith/IR/ArithBase.td"
include "mlir/Dialect/LLVMIR/LLVMEnums.td"
include "mlir/Dialect/LLVMIR/LLVMOpBase.td"
include "mlir/Dialect/Ptr/IR/PtrDialect.td"
include "Reussir/IR/ReussirDialect.td"
include "Reussir/IR/ReussirAttrs.td"
include "Reussir/IR/ReussirTypes.td"
include "Reussir/IR/ReussirInterfaces.td"

class ReussirOp<string mnemonic, list<Trait> traits>
    : Op<ReussirDialect, mnemonic, traits>;

//===----------------------------------------------------------------------===//
// IFRT kernel packaging and PJRT execution
//===----------------------------------------------------------------------===//

def ReussirIFRTBytecodeOp : ReussirOp<"ifrt.bytecode", [Symbol]> {
  let summary = "A standalone kernel's MLIR bytecode and BLAKE3 checksum";
  let description = [{
    Stores an outlined StableHLO module with a public tensor entry point named
    `main`. The checksum is the 32-byte BLAKE3 digest of `bytecode`, encoded
    as a 64-character hexadecimal string (emitted in lowercase).
    Runtime compilation must verify it before consulting the executable cache.
    Compile options and device assignment belong to each referencing call.
  }];
  let arguments = (ins SymbolNameAttr:$sym_name,
                       OptionalAttr<StrAttr>:$sym_visibility,
                       StrAttr:$bytecode, StrAttr:$checksum);
  let assemblyFormat = [{
    ($sym_visibility^)? $sym_name `bytecode` $bytecode `checksum` $checksum attr-dict
  }];
  let hasVerifier = 1;
}

def ReussirPJRTJitCallOp
    : ReussirOp<"pjrt.jit_call", [AttrSizedOperandSegments,
        DeclareOpInterfaceMethods<SymbolUserOpInterface>,
        MemoryEffects<[MemRead, MemWrite, MemAlloc, MemFree]>]> {
  let summary = "Execute a bytecode kernel through cached PJRT compilation";
  let description = [{
    References an `ifrt.bytecode` symbol. Inputs and outputs are IFRT arrays;
    control operands and the final result are IFRT completion dependencies.
    Devices, input/output aliases, and donation indices retain IFRT semantics.
    Optional `compile_options` carries serialized XLA CompileOptionsProto
    defaults. The runtime supplies omitted options and may override device
    placement, keeping array placement and execution consistent. Attached device
    assignments are hints expressed as IFRT logical IDs, not fixed placement.
    Borrowed RC inputs cannot be donated or aliased. Returned handles are owned
    and must be adopted once with `array.from_ifrt` during LLVM lowering.
    Runtime execution is synchronous and requires every array to use all call
    devices in call order. Donation guards carry static permission and any
    necessary runtime uniqueness check; `donation_mapping` records inputs proven
    to be the same array. The runtime chooses donors from the actual buffers.
    A `reussir.constant_inputs` array lists rank-zero 64-bit integer inputs
    whose values the runtime reads at each launch and specializes the kernel
    on; they cannot be donated.
  }];
  let arguments = (ins Variadic<AnyType>:$inputs,
                       Variadic<AnyType>:$control_inputs,
                       Variadic<I1>:$donation_guards,
                       SymbolRefAttr:$callee, DenseI32ArrayAttr:$devices,
                       OptionalAttr<StrAttr>:$compile_options,
                       DefaultValuedAttr<ArrayAttr, "{}">:$io_aliases,
                       DefaultValuedAttr<DenseI32ArrayAttr, "{}">:$donated_input_indices,
                       OptionalAttr<DictArrayAttr>:$arg_attrs,
                       OptionalAttr<DictArrayAttr>:$res_attrs,
                       DefaultValuedAttr<DenseI32ArrayAttr, "{}">:$donation_mapping);
  let results = (outs Variadic<AnyType>:$outputs, AnyType:$control_output);
  let assemblyFormat = [{
    $callee `(` $inputs `)` (`after` `(` $control_inputs^ `)`)?
    `on` `devices` $devices (`donation` `(` $donation_guards^ `)`)?
    attr-dict `:` functional-type(operands, results)
  }];
  let hasVerifier = 1;
}

def ReussirPJRTAfterOp : ReussirOp<"pjrt.after", [MemoryEffects<[MemRead]>]> {
  let summary = "Wait for borrowed PJRT arrays to materialize";
  let arguments = (ins Variadic<AnyType>:$inputs);
  let results = (outs AnyType:$control);
  let assemblyFormat = "$inputs attr-dict `:` functional-type(operands, results)";
  let hasVerifier = 1;
}

//===----------------------------------------------------------------------===//
// Generic Operations
//===----------------------------------------------------------------------===//

def ReussirPanicOp : ReussirOp<"panic", []> {
  let summary = "Panic the program";
  let description = [{
    `reussir.panic` panics the program
  }];

  let arguments = (ins Arg<StrAttr, "message">:$message);

  let assemblyFormat = [{
    $message attr-dict
  }];
}

def ReussirExpectOp : ReussirOp<"expect", [Pure]> {
  let summary = "Mark a condition as expected";
  let description = [{
    `reussir.expect` hints that a boolean condition is expected to evaluate to
    true on the hot path.
  }];

  let arguments = (ins I1:$condition, I1Attr:$expected);
  let results = (outs I1:$likely);

  let assemblyFormat = [{
    `(` $condition `:` type($condition) `,` $expected `)` `:` type($likely) attr-dict
  }];
}

//===----------------------------------------------------------------------===//
// Reussir Constructor Context Operations
//===----------------------------------------------------------------------===//
class ReussirCctxOp<string mnemonic, list<Trait> traits>
    : ReussirOp<"cctx."#mnemonic, traits>;

def ReussirCctxEmptyOp : ReussirCctxOp<"empty", [Pure]> {
  let summary = "Create the empty constructor context";
  let description = [{
    `reussir.cctx.empty` produces the identity context: applying it to a value
    yields the value itself, and extending it makes the plugged constructor
    the context's root.
  }];

  let results = (outs Res<ReussirCctxType, "empty context">:$ctx);
  let assemblyFormat = [{
    `:` qualified(type($ctx)) attr-dict
  }];
}

def ReussirCctxExtendOp
    : ReussirCctxOp<"extend", [MemoryEffects<[MemRead, MemWrite]>]> {
  let summary = "Plug a constructor into a context and refocus on its hole";
  let description = [{
    `reussir.cctx.extend` plugs `rcPtr` — a constructor freshly created with a
    hole (see the `holeFields` attribute on the fused `rc.create_*` ops) —
    into the context's hole, and yields the context refocused on `hole`, one
    of the plugged constructor's own holes. If the incoming context is empty,
    the plugged constructor becomes the new context's root.

    Both the incoming context and the hole are consumed: contexts are linear,
    and the refocused hole must be filled exactly once through the resulting
    context.
  }];

  let arguments = (ins Arg<ReussirCctxType, "context to extend">:$ctx,
      Arg<ReussirRcType, "constructor plugged into the hole">:$rcPtr,
      Arg<ReussirHoleType,
          "the plugged constructor's hole to refocus on">:$hole);
  let results = (outs Res<ReussirCctxType, "extended context">:$newCtx);
  let hasVerifier = 1;
  let assemblyFormat = [{
    `(` $ctx `:` qualified(type($ctx)) `)`
    `plug` `(` $rcPtr `:` qualified(type($rcPtr)) `)`
    `hole` `(` $hole `:` qualified(type($hole)) `)`
    `:` qualified(type($newCtx)) attr-dict
  }];
}

def ReussirCctxApplyOp
    : ReussirCctxOp<"apply", [MemoryEffects<[MemRead, MemWrite]>]> {
  let summary = "Complete a constructor context with a final value";
  let description = [{
    `reussir.cctx.apply` plugs `value` into the context's hole and yields the
    context's root — the now-complete value. Applying the empty context
    yields `value` itself. The context is consumed.
  }];

  let arguments = (ins Arg<ReussirCctxType, "context to complete">:$ctx,
      Arg<ReussirRcType, "value filling the final hole">:$value);
  let results = (outs Res<ReussirRcType, "completed value">:$result);
  let hasVerifier = 1;
  let assemblyFormat = [{
    `(` $ctx `:` qualified(type($ctx)) `)`
    `(` $value `:` qualified(type($value)) `)`
    `:` qualified(type($result)) attr-dict
  }];
}

//===----------------------------------------------------------------------===//
// Reussir Token Operation
//===----------------------------------------------------------------------===//

class ReussirTokenOp<string mnemonic, list<Trait> traits>
    : ReussirOp<"token."#mnemonic, traits>;

def ReussirTokenAllocOp : ReussirTokenOp<"alloc", []> {
  let summary = "Allocate memory token";
  let description = [{
    `reussir.token.alloc` allocates a memory token.
    ```mlir
    reussir.token.alloc : !reussir.token<align: 8, size: 16>
    ```
    A dynamically sized token (`token<align, ?>`) takes its byte size as an
    SSA operand instead (a dynamic-extent array box, whose size is
    `header + product(sizes) * elemsize`):
    ```mlir
    reussir.token.alloc(%bytes : index) : !reussir.token<align: 8, size: ?>
    ```
  }];

  let arguments = (ins Arg<Optional<Index>, "dynamic byte size">:$dynamicSize);

  let results =
      (outs Res<ReussirTokenType,
                "Allocated Memory Token", [MemAlloc<DefaultResource>]>:$token);

  let assemblyFormat = [{
    ( `(` $dynamicSize^ `:` `index` `)` )? `:` type($token) attr-dict
  }];

  let hasVerifier = 1;
}

def ReussirTokenFreeOp : ReussirTokenOp<"free", []> {
  let summary = "Free memory token";
  let description = [{
    `reussir.token.free` deallocates a memory token.
    ```mlir
    reussir.token.free (%x : !reussir.token<align: 8, size: 16>)
    ```
  }];

  let arguments =
      (ins Arg<AnyTypeOf<[ReussirTokenType, ReussirNullableTokenType]>,
               "Free Memory Token", [MemFree<DefaultResource>]>:$token);

  let assemblyFormat = [{
    `(` $token `:` type($token) `)` attr-dict
  }];
}

def ReussirTokenReinterpretOp : ReussirTokenOp<"reinterpret", [Pure]> {
  let summary = "Reinterpret memory token";
  let description = [{
    `reussir.token.reinterpret` reinterprets a token into a reference.
    ```mlir
    %reinterpreted = reussir.token.reinterpret 
      (%token : !reussir.token<align: 8, size: 8>) : !reussir.ref<i64>
    ```
    The layout of the token and the referenced type must match.
  }];

  let results =
      (outs Res<ReussirRefType, "reinterpreted reference">:$reinterpreted);
  let arguments = (ins Arg<ReussirTokenType, "Token to reinterpret">:$token);
  let assemblyFormat = [{
    `(` $token `:` type($token) `)` `:` qualified(type($reinterpreted)) attr-dict
  }];
  let hasVerifier = 1;
}

def ReussirTokenEnsureOp : ReussirTokenOp<"ensure", []> {
  let summary = "Ensure a nonnull token";
  let description = [{
    `reussir.token.ensure` converts a possibly nullable token to a token by 
    checking the nullability and allocate memory on need.
    ```mlir
    %result = reussir.token.ensure
      (%nullableToken : !reussir.nullable<!reussir.token<align: 8, size: 8>>)
      : !reussir.token<align: 8, size: 8>
    ```
    A dynamically sized result requires a byte-size operand for allocation
    on the null path. A nonnull token must already have a compatible layout;
    this operation does not resize it.
    ```mlir
    %result = reussir.token.ensure
      (%nullableToken : !reussir.nullable<!reussir.token<align: 8, size: ?>>)
      size(%bytes : index) : !reussir.token<align: 8, size: ?>
    ```
  }];
  let results = (outs Res<ReussirTokenType,
                          "output token", [MemAlloc<DefaultResource>]>:$result);
  let arguments =
      (ins Arg<ReussirNullableTokenType,
               "input token", [MemFree<DefaultResource>]>:$nullableToken,
          Arg<Optional<Index>, "dynamic byte size">:$dynamicSize);
  let assemblyFormat = [{
    `(` $nullableToken `:` type($nullableToken) `)`
    (`size` `(` $dynamicSize^ `:` `index` `)`)? `:` type($result) attr-dict
  }];
  let hasVerifier = 1;
}

def ReussirTokenLaunderOp : ReussirTokenOp<"launder", []> {
  let summary = "Launder a token";
  let description = [{
    `reussir.token.launder` launders a token for reuse.
    ```mlir
    %result = reussir.token.launder
      (%token : !reussir.token<align: 8, size: 8>) 
      : !reussir.token<align: 8, size: 8>
    ```
  }];
  let results = (outs Res<ReussirTokenType,
                          "output token", [MemAlloc<DefaultResource>]>:$result);
  let arguments = (ins Arg<ReussirTokenType,
                           "input token", [MemFree<DefaultResource>]>:$token);
  let assemblyFormat = [{
    `(` $token `:` type($token) `)` `:` type($result) attr-dict
  }];
}

def ReussirTokenReallocOp : ReussirTokenOp<"realloc", []> {
  let summary = "Reallocate a token";
  let description = [{
    `reussir.token.realloc` converts a possibly nullable token to a token by checking
    the nullability and reallocate the memory on need. During the process, if the original
    layout and the new layout are different, the memory will be reallocated, such reallocation
    may happen in place depending on the allocator and the new size.

    The block's contents are NOT preserved across the resize: the operand token is dead
    storage about to be overwritten (token reuse), so the runtime relocates with a plain
    free + alloc instead of a copying realloc — the runtime entry points are declared
    `allockind("realloc,uninitialized,...")` accordingly.

    ```mlir
    %realloced = reussir.token.realloc
      (%token : !reussir.token<align: 8, size: 8>) 
      : !reussir.token<align: 8, size: 16>
    ```
    A dynamically sized result takes its requested byte size as an SSA operand:
    ```mlir
    %realloced = reussir.token.realloc
      (%token : !reussir.token<align: 8, size: ?>)
      size(%bytes : index) : !reussir.token<align: 8, size: ?>
    ```
  }];

  let arguments =
      (ins Arg<AnyTypeOf<[ReussirTokenType, ReussirNullableTokenType]>,
               "Target Token to Realloc", [MemFree<DefaultResource>]>:$token,
          Arg<Optional<Index>, "dynamic byte size">:$dynamicSize);

  let results = (outs Res<
      ReussirTokenType,
      "Reallocated Memory Token", [MemAlloc<DefaultResource>]>:$realloced);

  let assemblyFormat = [{
    `(` $token `:` type($token) `)`
    (`size` `(` $dynamicSize^ `:` `index` `)`)? `:` type($realloced) attr-dict
  }];
  let hasVerifier = 1;
}
//===----------------------------------------------------------------------===//
// Reussir Nullable Operations
//===----------------------------------------------------------------------===//
class ReussirNullableOp<string mnemonic, list<Trait> traits>
    : ReussirOp<"nullable."#mnemonic, traits>;

def ReussirNullableCheckOp : ReussirNullableOp<"check", [Pure]> {
  let summary = "Check if a nullable token is null";
  let description = [{
    `reussir.nullable.check` checks if a nullable token is null.
    ```mlir
    %flag = reussir.nullable.check
      (%nullable : !reussir.nullable<token<align: 8, size: 8>>) : i1
    ```
  }];

  let results = (outs Res<I1, "is null">:$flag);
  let arguments = (ins Arg<ReussirNullableType, "nullable pointer">:$nullable);
  let assemblyFormat = [{
    `(` $nullable `:` type($nullable) `)` `:` type($flag) attr-dict
  }];
}

def ReussirNullableCreateOp : ReussirNullableOp<"create", [Pure]> {
  let summary = "Create a nullable token";
  let description = [{
    `reussir.nullable.create` creates a nullable token.
    It can accept a inner pointer, which means it is acutally non-nullable,
    or it can be a null pointer if there is no input argument.
    ```mlir
    %nullable = 
      reussir.nullable.create : !reussir.nullable<!reussir.rc<index>>
    ```
  }];

  let results = (outs Res<ReussirNullableType, "nullable pointer">:$nullable);
  let arguments = (ins Optional<ReussirNonNullPointerType>:$ptr);
  let assemblyFormat = [{
    ( `(` $ptr^ `:` type($ptr) `)` )? `:` type($nullable) attr-dict
  }];
}

// this is a high-level scf operation,
// should be expanded before basic ops lowering pass
def ReussirNullableDispatchOp
    : ReussirNullableOp<
          "dispatch", [RecursiveMemoryEffects, RecursivelySpeculatable,
                       DeclareOpInterfaceMethods<
                           RegionBranchOpInterface, ["getSuccessorInputs"]>]> {
  let summary = "Dispatch a nullable token";
  let description = [{
    `reussir.nullable.dispatch` is a high-level structured control flow operation.
    It takes a nullable pointer and two regions where the first region accepts a 
    non-nullable pointer and second region has no region argument. Both regions
    must be terminated by `reussir.scf.yield` operation.

    ```mlir
    %flag = reussir.nullable.dispatch 
      (%nullable : !reussir.nullable<!reussir.rc<i64>>) -> i1 {
      nonnull -> {
        ^bb0(%nonnull_ptr : !reussir.rc<i64>):
          %true = arith.constant 1 : i1
          reussir.scf.yield %true : i1
      }
      null -> {
        ^bb0:
          %false = arith.constant 0 : i1
          reussir.scf.yield %false : i1
      }
    }
    ```
  }];

  let arguments = (ins Arg<ReussirNullableType, "nullable pointer">:$nullable);
  let results = (outs Res<Optional<AnyType>, "dispatched value">:$value);
  let regions = (region SizedRegion<1>:$nonNullRegion,
      SizedRegion<1>:$nullRegion);

  let assemblyFormat = [{
    `(` $nullable `:` type($nullable) `)` ( `->` type($value)^)? `{` `\n`
      `nonnull` `->` $nonNullRegion `\n`
      `null` `->` $nullRegion
    `}` attr-dict
  }];

  let hasVerifier = 1;
}

def ReussirNullableCoerceOp : ReussirNullableOp<"coerce", [Pure]> {
  let summary = "Coerce a nullable token to a non-nullable token";
  let description = [{
    `reussir.nullable.coerce` coerces a nullable token to a non-nullable token.
    This operation is a placeholder to make sure type is consistent during 
    intermediate lowering steps. Higher-level IR generation should typically use
    the `reussir.nullable.dispatch` operation to handle nullable tokens.

    ```mlir
    %nonnull = reussir.nullable.coerce 
      (%nullable : !reussir.nullable<!reussir.token<align: 8, size: 8>>) 
      : !reussir.token<align: 8, size: 8>
    ```
  }];

  let results =
      (outs Res<ReussirNonNullPointerType, "non-null pointer">:$nonnull);
  let arguments = (ins Arg<ReussirNullableType, "nullable pointer">:$nullable);
  let assemblyFormat = [{
    `(` $nullable `:` type($nullable) `)` `:` type($nonnull) attr-dict
  }];
  let hasVerifier = 1;
}

//===----------------------------------------------------------------------===//
// Reussir RC Operations
//===----------------------------------------------------------------------===//
class ReussirRcOp<string mnemonic, list<Trait> traits>
    : ReussirOp<"rc."#mnemonic, traits>;

def ReussirRcIncOp : ReussirRcOp<"inc", []> {
  let summary = "Increment reference count";
  let description = [{
    `reussir.rc.inc` adds `delta` to the reference count of an RC pointer.
    `unsafe` marks a manual retain. Ownership optimizations must not remove
    it, move a count change of the object across it, or specialize its object
    as borrowed.
    The optional index operand defaults to one. Delta must be non-negative
    and the resulting count must fit the reference-count representation.
    ```mlir
    reussir.rc.inc (%rc_ptr : !reussir.rc<i64>)
    ```
  }];

  let arguments = (ins Arg<ReussirRcType, "Reference to increment",
      [MemRead, MemWrite]>:$rcPtr, Optional<Index>:$delta,
      UnitAttr:$unsafe);

  let assemblyFormat = [{
    `(` $rcPtr `:` qualified(type($rcPtr)) `)` (`by` $delta^)? attr-dict
  }];

  let builders = [OpBuilder<(ins "mlir::Value":$rcPtr), [{
    build($_builder, $_state, rcPtr, mlir::Value{});
  }]>];
  let extraClassDeclaration = [{ bool isSingleAcquire(); }];
  let hasVerifier = 1;
}

def ReussirRcDecOp
    : ReussirRcOp<"dec",
                  [MemoryEffects<[MemRead, MemWrite, MemFree]>,
                   DeclareOpInterfaceMethods<TokenProducerInterface>,
                   DeclareOpInterfaceMethods<SymbolUserOpInterface>]> {
  let summary = "Decrement reference count";
  let description = [{
    `reussir.rc.dec` decrements the reference count of a RC pointer.
    If the reference count reaches zero, the memory will not be freed immediately.
    Rather, a nullable token is returned.
    ```mlir
    %nullable = reussir.rc.dec (%rc_ptr : !reussir.rc<i64>) -> 
      !reussir.nullable<!reussir.token<align: 8, size: 8>>
    ```

    `cleanup(@hook, ...)` declares the FFI hooks reachable through this drop.
    `unsafe` marks a manual release. Ownership optimizations must not
    remove, defer, or fuse it into member transfers; it cannot destructure.
    Its expansion carries the mark on `rc.fetch` or `rc.fetch_sub`.

    For rigid RC pointer, this operation is basically a function call to
    __reussir_release_rigid_object. There is no token shall be returned.
  }];

  let arguments = (ins Arg<ReussirRcType, "Reference to decrement">:$rcPtr,
      OptionalAttr<IndexAttr>:$destructureTag,
      OptionalAttr<DenseI64ArrayAttr>:$boundMembers,
      OptionalAttr<FlatSymbolRefArrayAttr>:$cleanup, UnitAttr:$unsafe);
  let results = (outs Res<Optional<ReussirNullableTokenType>,
                          "Nullable token">:$nullableToken);

  let extraClassDeclaration = [{
    /// Whether this decrement *destructures* its box: the consumer took
    /// ownership of the `boundMembers` (their retain/release pairs were
    /// fused away). It expands shallowly instead of through the transitive
    /// drop glue: on the unique path the bound members transfer with the
    /// consumer (only unbound managed members are released) and the box
    /// becomes a token; on the shared path the bound members are retained
    /// and the count drops. Two shapes exist: a pattern match on the variant
    /// arm `destructureTag` (introduced by `reussir-rc-dispatch-fusion`),
    /// and a tagless *compound* destructuring whose bound members index the
    /// record itself (a rebuild-style consumer that reads fields and then
    /// releases the box). Cancelled against a preceding increment (bound
    /// retains rematerialize) by `reussir-inc-dec-cancellation`.
    bool isDestructuring() { return getBoundMembersAttr() != nullptr; }
    bool isVariantDestructuring() {
      return getDestructureTagAttr() != nullptr;
    }
    /// The record view whose members a destructuring decrement transfers —
    /// the variant arm's payload behind a tag coerce, or the compound
    /// record itself — materialized as (payload type, payload reference) at
    /// the builder's insertion point.
    std::pair<reussir::RecordType, mlir::Value>
    destructuredPayloadAndRef(mlir::OpBuilder &builder);
    /// Rematerializes the fused-away bound-member retains at the builder's
    /// insertion point: the shared path (or a cancelled release) keeps the
    /// box alive, so the consumer needs its own references — an `rc.inc`
    /// per shared member, a `ref.acquire` per value-record member.
    void rematerializeBoundRetains(mlir::OpBuilder &builder);
  }];

  let assemblyFormat = [{
    `(` $rcPtr `:` qualified(type($rcPtr)) `)` 
    (`:` type($nullableToken)^)? 
    custom<Cleanup>($cleanup) attr-dict
  }];

  let builders = [OpBuilder<(ins "mlir::Type":$nullableToken,
      "mlir::Value":$rcPtr,
      CArg<"mlir::IntegerAttr", "{}">:$destructureTag,
      CArg<"mlir::DenseI64ArrayAttr", "{}">:$boundMembers), [{
    build($_builder, $_state, nullableToken, rcPtr, destructureTag, boundMembers,
          collectCleanupHooks($_builder, rcPtr.getType()));
  }]>];

  let hasVerifier = 1;
}

def ReussirRcFetchOp
    : ReussirRcOp<
          "fetch", [DeclareOpInterfaceMethods<MemoryEffectsOpInterface>]> {
  let summary = "Fetch the reference count of a RC pointer";
  let description = [{
    `reussir.rc.fetch` fetches the current reference count from a RC pointer.

    This serves as a low-level operation to implement `reussir.rc.dec` and
    related RC management transforms. It is not recommended to use this
    operation directly.
  }];

  let arguments = (ins Arg<ReussirRcType, "Reference to inspect">:$rcPtr,
      UnitAttr:$unsafe);
  let results = (outs Res<Index, "Reference count">:$refCount);

  let assemblyFormat = [{
    `(` $rcPtr `:` qualified(type($rcPtr)) `)` `:` type($refCount) attr-dict
  }];
}

def ReussirRcFetchSubOp : ReussirRcOp<"fetch_sub", []> {
  let summary = "Atomically decrement the reference count, returning the "
                "previous value";
  let description = [{
    `reussir.rc.fetch_sub` atomically subtracts one from the reference count
    of an atomic RC pointer and returns the count's *previous* value. It
    lowers to an acquire-release `atomicrmw sub`: the release half orders
    this thread's uses of the box before the decrement becomes visible, and
    the acquire half lets the final decrementer (the one that observes a
    previous count of 1) see every other thread's uses before it destroys
    the box.

    Together with the `old == 1` test this is the atomic counterpart of the
    plain `rc.fetch` / `rc.set` pair the nonatomic decrement expansion uses —
    the subtraction is already published, so the shared path stores nothing.
    Like those, it is a low-level operation for the RC management transforms,
    not for direct use.
  }];

  let arguments = (ins Arg<ReussirRcType, "Reference to decrement",
      [MemRead, MemWrite]>:$rcPtr, UnitAttr:$unsafe);
  let results = (outs Res<Index, "Previous reference count">:$refCount);

  let assemblyFormat = [{
    `(` $rcPtr `:` qualified(type($rcPtr)) `)` `:` type($refCount) attr-dict
  }];

  let hasVerifier = 1;
}

def ReussirRcSetOp : ReussirRcOp<"set", []> {
  let summary = "Set the reference count of a RC pointer";
  let description = [{
    `reussir.rc.set` writes a reference count to a RC pointer.

    This serves as a low-level operation to implement `reussir.rc.dec` and
    related RC management transforms. It is not recommended to use this
    operation directly. An atomic RC pointer's count can never be blind
    stored — atomic boxes are decremented with `reussir.rc.fetch_sub`.
  }];

  let arguments =
      (ins Arg<ReussirRcType, "Reference to update", [MemWrite]>:$rcPtr,
          Arg<Index, "New reference count">:$refCount);

  let assemblyFormat = [{
    `(` $rcPtr `:` qualified(type($rcPtr)) `,`
    $refCount `:` type($refCount) `)` attr-dict
  }];

  let hasVerifier = 1;
}

def ReussirRcCreateOp
    : ReussirRcOp<
          "create", [AttrSizedOperandSegments,
                     DeclareOpInterfaceMethods<SymbolUserOpInterface>,
                     DeclareOpInterfaceMethods<TokenAcceptorInterface>]> {
  let summary = "Create a RC pointer";
  let description = [{
    `reussir.rc.create` creates a RC pointer from a value.
    The memory resource can be provided by an optional token. It additionally accepts
    a region argument.

    RC pointer created solely from token has shared capability, while RC pointer 
    created with region has flex capability.

    When a token is provided, its layout must meet the underlying Rc box layout.

    The created RC pointer will have reference count 1.

    RC with default capability:
    ```mlir
    %token = reussir.token.alloc : !reussir.token<align: 8, size: 16>
    %val = arith.constant 42 : i64
    %rc_ptr = reussir.rc.create value(%val : i64) 
      token(%token : !reussir.token<align: 8, size: 16>)
      : !reussir.rc<i64>
    ```

    RC with flex capability:
    ```mlir
    func.func @region_funcion(%region: !reussir.region) {
      %token = reussir.token.alloc : !reussir.token<align: 8, size: 32>
      %val = arith.constant 42 : i64
      %rc_ptr = reussir.rc.create 
        value (%val : i64) 
        token (%token : !reussir.token<align: 8, size: 32>) 
        region (%region : !reussir.region)
        : !reussir.rc<i64, flex>
      func.return
    }
    ```
  }];

  let arguments = (ins Arg<AnyType, "value">:$value,
      Optional<ReussirTokenType>:$token, Optional<ReussirRegionType>:$region,
      OptionalAttr<FlatSymbolRefAttr>:$vtable, UnitAttr:$skipRc);
  let results = (outs Res<ReussirRcType, "Created RC pointer">:$rcPtr);

  let assemblyFormat = [{
    `value` `(` $value `:` type($value) `)` 
    oilist ( 
      `token` `(` $token `:` type($token) `)`
    | `region` `(` $region `:` type($region) `)` 
    | `vtable` `(` $vtable `)`
    | `skip_rc` $skipRc
    )
    `:` qualified(type($rcPtr)) attr-dict
  }];

  let hasVerifier = 1;
  let extraClassDeclaration = [{
    bool needsVTable() {
      auto recordType = llvm::dyn_cast<RecordType>(getValue().getType());
      // A region-allocated object always needs a vtable: the region reclaims
      // every object it owns and reads the vtable for its layout (and any
      // drop/scan) to do so, even when the payload is trivially copyable.
      return getRegion() && recordType;
    }
  }];
}

def ReussirRcCreateCompoundOp
    : ReussirRcOp<"create_compound",
                  [AttrSizedOperandSegments,
                   DeclareOpInterfaceMethods<SymbolUserOpInterface>,
                   DeclareOpInterfaceMethods<TokenAcceptorInterface>]> {
  let summary = "Create a RC pointer from a compound record payload";
  let description = [{
    `reussir.rc.create_compound` fuses `reussir.record.compound` and
    `reussir.rc.create` into a single operation. It stores the record fields
    directly into the RC box payload.
  }];

  let arguments = (ins Variadic<AnyType>:$fields,
      Optional<ReussirTokenType>:$token, Optional<ReussirRegionType>:$region,
      OptionalAttr<FlatSymbolRefAttr>:$vtable, UnitAttr:$skipRc,
      OptionalAttr<DenseI64ArrayAttr>:$skipFields,
      OptionalAttr<DenseI64ArrayAttr>:$holeFields);
  let results = (outs Res<ReussirRcType, "Created RC pointer">:$rcPtr,
      Variadic<ReussirHoleType>:$holes);

  let assemblyFormat = [{
    (`(` $fields^ `:` type($fields) `)`)? 
    oilist (
      `token` `(` $token `:` type($token) `)`
    | `region` `(` $region `:` type($region) `)`
    | `vtable` `(` $vtable `)`
    | `skip_rc` $skipRc
    )
    `:` qualified(type($rcPtr)) (`,` qualified(type($holes))^)? attr-dict
  }];

  let hasVerifier = 1;
  let extraClassDeclaration = [{
    RecordType getRecordType() {
      return llvm::dyn_cast<RecordType>(getRcPtr().getType().getElementType());
    }

    bool needsVTable() {
      auto recordType = getRecordType();
      // A region-allocated object always needs a vtable: the region reclaims
      // every object it owns and reads the vtable for its layout (and any
      // drop/scan) to do so, even when the payload is trivially copyable.
      return getRegion() && recordType;
    }
  }];
}

def ReussirRcCreateVariantOp
    : ReussirRcOp<"create_variant",
                  [AttrSizedOperandSegments,
                   DeclareOpInterfaceMethods<SymbolUserOpInterface>,
                   DeclareOpInterfaceMethods<TokenAcceptorInterface>]> {
  let summary = "Create a RC pointer from a variant record payload";
  let description = [{
    `reussir.rc.create_variant` fuses `reussir.record.variant` and
    `reussir.rc.create` into a single operation. When the selected variant
    payload is itself a compound record, the compound fields can be carried
    directly to represent a fully fused `variant(compound(...))` materialization.
  }];

  let arguments = (ins Arg<IndexAttr, "tag">:$tag, Optional<AnyType>:$value,
      Variadic<AnyType>:$fields, Optional<ReussirTokenType>:$token,
      Optional<ReussirRegionType>:$region,
      OptionalAttr<FlatSymbolRefAttr>:$vtable, UnitAttr:$skipRc,
      OptionalAttr<DenseI64ArrayAttr>:$skipFields,
      OptionalAttr<DenseI64ArrayAttr>:$holeFields);
  let results = (outs Res<ReussirRcType, "Created RC pointer">:$rcPtr,
      Variadic<ReussirHoleType>:$holes);

  let hasVerifier = 1;
  let extraClassDeclaration = [{
    RecordType getRecordType() {
      return llvm::dyn_cast<RecordType>(getRcPtr().getType().getElementType());
    }

    bool needsVTable() {
      auto recordType = getRecordType();
      // A region-allocated object always needs a vtable: the region reclaims
      // every object it owns and reads the vtable for its layout (and any
      // drop/scan) to do so, even when the payload is trivially copyable.
      return getRegion() && recordType;
    }
  }];
}

def ReussirRcTaggedOp : ReussirRcOp<"tagged", [Pure]> {
  let summary = "Materialize a nullary variant as a pointer immediate";
  let description = [{
    `reussir.rc.tagged` produces an rc pointer encoding a *nullary* variant
    (an arm whose payload is an empty compound) as an unboxed immediate. No
    allocation takes place — no token is ever attached — and no observable
    reference counting happens: the value points at a per-tag dummy box (a
    static global shaped like a real box header `{refcount, tag}`), so
    refcount/uniqueness/tag reads through it land in well-formed memory and
    observe a never-unique shared header — the hot lowerings need no
    immediate-checks at all; only the few guarded refcount *stores* must
    avoid writing the dummy box.

    The op itself is encoding-agnostic; the module's
    `reussir.special_ptr_tag` attribute selects how the immediate is
    encoded at LLVM lowering:
      * `immortal` (any target): the immediate is the dummy box address,
        plain; guards recognize immediates by the dummy refcount's
        immortal magnitude.
      * `tbi` (aarch64, 64-bit): additionally ORs `(tag + 1) << 56` into
        the pointer's top byte (hardware top-byte-ignore masks it on data
        accesses), so the tag also decodes from the pointer without a
        memory access; guards test the top byte.

    Under both encodings the op reserves one byte for the tag, `0` meaning
    "untagged, a real box pointer". The bound exists for the *guards*: under
    `tbi` a zero top byte is the classifier for "real box, stores may
    proceed", so every immediate must carry a nonzero top byte — an
    unencodable arm must stay a real box (see the scheme invariant at
    `kSpecialPtrTagAttr`). The verifier enforces `tag + 1 <= 0xFF` under
    both encodings so the same IR stays valid under either. The range is a
    *type-level* eligibility concern (`RcType::mayCarrySpecialPointerTag`
    refuses types whose nullary arms exceed the slot); per arm, "nullary on
    a taggable type" alone decides immediate-vs-boxed, and hence
    token-vs-no-token.
    ```mlir
    %leaf = reussir.rc.tagged tag(1) : !reussir.rc<!reussir.record<...>>
    ```
  }];

  let arguments = (ins Arg<IndexAttr, "tag">:$tag);
  let results = (outs Res<ReussirRcType, "tagged immediate">:$rcPtr);
  let assemblyFormat = [{
    `tag` `(` $tag `)` `:` qualified(type($rcPtr)) attr-dict
  }];
  let hasVerifier = 1;
}

def ReussirRcCompareImmortalOp : ReussirRcOp<"compare_immortal", [Pure]> {
  let summary = "Test an rc value against a nullary variant's immediate";
  let description = [{
    `reussir.rc.compare_immortal` answers whether an rc value *is* the
    unboxed immediate of the nullary variant arm `tag`, without accessing
    memory. TBI compares the pointer's top byte with `tag + 1`; the immortal
    encoding compares the pointer with the arm's per-tag dummy box.

    Under the special-pointer-tag scheme every construction of a nullary arm
    of a taggable type yields the immediate (the scheme invariant at
    `kSpecialPtrTagAttr`), so for such an arm this comparison is *exact*:
    true iff the value's tag is `tag`. Dispatch lowering uses it to peel
    nullary arms off a `record.dispatch` before the generic tag-load
    dispatch, avoiding a dependent load in pointer-chasing kernels.

    ```mlir
    %is_leaf = reussir.rc.compare_immortal (%rc : !reussir.rc<...>) tag(1)
    ```
  }];

  let arguments = (ins Arg<ReussirRcType, "rc pointer to classify">:$rcPtr,
      Arg<IndexAttr, "tag">:$tag);
  let results =
      (outs Res<I1, "whether the value is the arm's immediate">:$result);
  let assemblyFormat = [{
    `(` $rcPtr `:` qualified(type($rcPtr)) `)` `tag` `(` $tag `)` attr-dict
  }];
  let hasVerifier = 1;
}

def ReussirRcIsImmediateOp : ReussirRcOp<"is_immediate", [Pure]> {
  let summary = "Test whether an rc value is the immediate of a nullary arm";
  let description = [{
    `reussir.rc.is_immediate` answers whether an rc value is the unboxed
    immediate of any nullary arm of its variant type. It does not access
    memory.

    Under the TBI encoding, it is one test of the pointer's top byte, for
    any number of nullary arms: an immediate has `tag + 1` there, and a real
    box has zero. Under the immortal encoding, it compares the pointer with
    the dummy box of each nullary arm. Without the special-pointer-tag
    scheme, no value is an immediate, and the result is false.

    ```mlir
    %imm = reussir.rc.is_immediate (%rc : !reussir.rc<...>)
    ```
  }];

  let arguments = (ins Arg<ReussirRcType, "rc pointer to classify">:$rcPtr);
  let results =
      (outs Res<I1, "whether the value is an immediate">:$result);
  let assemblyFormat = [{
    `(` $rcPtr `:` qualified(type($rcPtr)) `)` attr-dict
  }];
  let hasVerifier = 1;
}

def ReussirRcReinterpretOp : ReussirRcOp<"reinterpret", []> {
  let summary = "Reinterpret a Rc pointer into a token";
  let description = [{
    `reussir.rc.reinterpret` reinterprets a Rc pointer into a token.

    The token layout must meet the underlying Rc box layout.

    Like `reussir.token.launder`, this is modeled as freeing the input object
    and allocating the output token even though the storage is the same: the
    box's lifetime ends here and its memory is reborn as a token. The free
    effect also keeps the op (and any region holding it) out of dead-code
    elimination — a minted token is a *responsibility*; its result may be
    temporarily unconsumed until token reuse either matches it to an acceptor
    or materializes the `token.free`.
  }];

  let results = (outs Res<ReussirTokenType, "reinterpreted token",
      [MemAlloc<DefaultResource>]>:$reinterpreted);
  let arguments = (ins Arg<ReussirRcType, "Rc pointer to reinterpret",
      [MemFree<DefaultResource>]>:$rcPtr);
  let assemblyFormat = [{
    `(` $rcPtr `:` qualified(type($rcPtr)) `)` `:` qualified(type($reinterpreted)) attr-dict
  }];
  let hasVerifier = 1;
}

// The following is an intermediate placeholder for regional rc freezing
def ReussirRcFreezeOp : ReussirRcOp<"freeze", []> {
  let summary = "Freeze a Rc pointer into a reference";
  let description = [{
    `reussir.rc.freeze` freezes a Rc pointer into a reference.
  }];

  let results = (outs Res<ReussirRcType, "frozen rc">:$frozen);
  let arguments = (ins Arg<ReussirRcType, "Rc pointer to freeze">:$rcPtr);
  let assemblyFormat = [{
    `(` $rcPtr `:` qualified(type($rcPtr)) `)` `:` qualified(type($frozen)) attr-dict
  }];
  let hasVerifier = 1;
}

//===----------------------------------------------------------------------===//
// Reussir RC Borrow Operation
//===----------------------------------------------------------------------===//
def ReussirRcBorrowOp : ReussirRcOp<"borrow", [Pure]> {
  let summary = "Borrow a RC pointer";
  let description = [{
    `reussir.rc.borrow` borrows a RC pointer, which gives you an access reference 
    to the underlying value. The shared/flex/rigid capability from Rc will be inherited
    by the borrowed reference. Additionally, the result reference can be of unspecified
    capability. The borrow will not change the reference count of the RC pointer.
    ```mlir
    %token = reussir.token.alloc : !reussir.token<align: 8, size: 8>
    %rc_ptr = reussir.rc.create 
      value(%val : i64) 
      token(%token : !reussir.token<align: 8, size: 8>) : !reussir.rc<i64>
    %ref = reussir.rc.borrow 
      (%rc_ptr : !reussir.rc<i64>) : !reussir.ref<i64 shared>
    ```
  }];

  let arguments = (ins Arg<ReussirRcType, "RC pointer to borrow">:$rcPtr);
  let results = (outs Res<ReussirRefType, "Borrowed reference">:$borrowed);

  let assemblyFormat = [{
    `(` $rcPtr `:` qualified(type($rcPtr)) `)` `:` qualified(type($borrowed)) attr-dict
  }];

  let hasVerifier = 1;
}

//===----------------------------------------------------------------------===//
// Rc IsUnique Operation
//===----------------------------------------------------------------------===//
def ReussirRcIsUniqueOp
    : ReussirRcOp<
          "is_unique", [DeclareOpInterfaceMethods<MemoryEffectsOpInterface>]> {
  let summary = "Check if a RC pointer is unique";
  let description = [{
    `reussir.rc.is_unique` checks if a RC pointer is unique.
  }];
  let arguments = (ins Arg<ReussirRcType, "RC pointer to check">:$rcPtr);
  let results = (outs Res<I1, "Is unique">:$isUnique);
  let assemblyFormat = [{
    `(` $rcPtr `:` qualified(type($rcPtr)) `)` `:` type($isUnique) attr-dict
  }];
  let hasVerifier = 1;
}

def ReussirRcAssumeUniqueOp : ReussirRcOp<"assume_unique", []> {
  let summary = "Assume that a RC pointer is unique";
  let description = [{
    `reussir.rc.assume_unique` asserts that a RC pointer is unique and is
    intended to lower to `llvm.assume`.
  }];
  let arguments =
      (ins Arg<ReussirRcType, "RC pointer to assume unique">:$rcPtr);
  let assemblyFormat = [{
    `(` $rcPtr `:` qualified(type($rcPtr)) `)` attr-dict
  }];
  let hasVerifier = 1;
}

//===----------------------------------------------------------------------===//
// Reussir Record Operations
//===----------------------------------------------------------------------===//
class ReussirRecordOp<string mnemonic, list<Trait> traits>
    : ReussirOp<"record."#mnemonic, traits>;

def ReussirRecordCompoundOp : ReussirRecordOp<"compound", [Pure]> {
  let summary = "Create a compound record";
  let description = [{
    `reussir.record.compound` creates a compound record.
  }];

  let arguments = (ins Variadic<AnyType>:$fields);
  let results = (outs Res<ReussirCompoundType, "Created record">:$compound);

  let assemblyFormat = [{
    (`(` $fields^ `:` type($fields) `)`)? `:` qualified(type($compound)) attr-dict
  }];

  let hasVerifier = 1;
}

def ReussirRecordExtractOp : ReussirRecordOp<"extract", [Pure]> {
  let summary = "Extract a field from a record";
  let description = [{
    `reussir.record.extract` extracts a field from a record.
  }];

  let arguments = (ins Arg<ReussirRecordType, "Record to extract from">:$record,
      Arg<IndexAttr, "field index">:$index);
  let results = (outs Res<AnyType, "Extracted field">:$field);

  let assemblyFormat = [{
    `(` $record `:` qualified(type($record)) `)` `[` $index `]` `:` qualified(type($field)) attr-dict
  }];

  let hasVerifier = 1;
}

def ReussirRecordVariantOp : ReussirRecordOp<"variant", [Pure]> {
  let summary = "Create a variant record";
  let description = [{
    `reussir.record.variant` creates a variant record.
  }];

  let arguments = (ins Arg<IndexAttr, "tag">:$tag,
      Arg<AnyType, "value">:$value);
  let results = (outs Res<ReussirVariantType, "Created record">:$variant);

  let assemblyFormat = [{
   `[` $tag `]` `(` $value `:` type($value) `)` 
   `:` qualified(type($variant)) attr-dict
  }];

  let hasVerifier = 1;
}

def ReussirRecordTagOp : ReussirRecordOp<"tag", []> {
  let summary = "Get the tag of a variant record";
  let description = [{
    `reussir.record.tag` gets the tag of a variant record.

    The input must be a reference to a variant record.
  }];

  let arguments =
      (ins Arg<ReussirRefType, "variant record", [MemRead]>:$variant);
  let results = (outs Res<Index, "tag">:$tag);

  let assemblyFormat = [{
    `(` $variant `:` qualified(type($variant)) `)` `:` type($tag) attr-dict
  }];

  let hasVerifier = 1;
}

// This is a high-level scf operation,
// should be expanded before basic ops lowering pass
def ReussirRecordDispatchOp
    : ReussirRecordOp<
          "dispatch", [DeclareOpInterfaceMethods<MemoryEffectsOpInterface>,
                       DeclareOpInterfaceMethods<
                           RegionBranchOpInterface, ["getSuccessorInputs"]>]> {
  let summary = "Dispatch a record";
  let description = [{
    `reussir.record.dispatch` is a high-level structured control flow operation.

    It provides a way to dispatch based on the tag of a variant record.
    The input must be a reference to a variant record.

    It can produce a optional value. If the result presents, all child regions 
    must yield a value of the same type.

    Each branch takes the form `[tag0, tag1, ...] -> region`. If it is a single tag, then
    the region should accept a reference to target variant element type. 
    If it is a set of tags, the region must not have any argument.

    If the dispatch operation has separated regions for each tag, this operation
    will be directly lowered to a scf.index_switch operation. Otherwise, it will
    be expanded into 2 consecutive scf.index_switch operations, where the first
    one dispatches tags to region indices and the second one dispatches the
    region indices to the actual regions.

    Canonicalization merges regions that do not use their argument and hold
    the same operations into one region over the union of their tags, unless
    they box a value of the dispatched record's type.
  }];

  let arguments = (ins Arg<ReussirRefType, "variant record">:$variant,
      ArrayAttr:$tagSets);
  let results = (outs Res<Optional<AnyType>, "output value">:$value);
  let regions = (region VariadicRegion<SizedRegion<1>>:$regions);

  let hasCustomAssemblyFormat = 1;
  let hasVerifier = 1;
  let hasCanonicalizer = 1;
}

def ReussirRecordCoerceOp : ReussirRecordOp<"coerce", [Pure]> {
  let summary = "Coerce a variant reference to a non-variant reference";
  let description = [{
    `reussir.record.coerce` coerces a variant reference to a non-variant reference.
    This operation is a placeholder to make sure type is consistent during
    intermediate lowering steps. Higher-level IR generation should typically use
    the `reussir.record.dispatch` operation to handle variant references.

    The operation itself is basically a GEP[0, 1] operation on the input pointer.
  }];

  let results = (outs Res<ReussirRefType, "coerced pointer">:$coerced);
  let arguments = (ins IndexAttr:$tag,
      Arg<ReussirRefType, "variant reference">:$variant);
  let assemblyFormat = [{
    `[` $tag `]` 
    `(` $variant `:` qualified(type($variant)) `)` 
    `:` qualified(type($coerced)) attr-dict
  }];
  let hasVerifier = 1;
}

//===----------------------------------------------------------------------===//
// Reussir array operations
//===----------------------------------------------------------------------===//
class ReussirArrayOp<string mnemonic, list<Trait> traits>
    : ReussirOp<"array."#mnemonic, traits>;

def ReussirArrayToIfrtOp
    : ReussirArrayOp<"to_ifrt", [MemoryEffects<[MemRead]>]> {
  let summary = "Borrow a target array for IFRT calls without copying data";
  let description = [{
    Exposes the device buffers as an IFRT array. The RC owner must stay alive
    and immutable until all uses complete. Calls must neither donate nor alias
    this input. Currently only direct `ifrt.Call`, `ifrt.CallLoadedExecutable`,
    `reussir.pjrt.jit_call`, and `ifrt.After` uses in the same block are supported.

    Shape (including dynamic dimensions), element type, ordered devices,
    sharding, memory kind, and layout must match exactly. Absent target sharding
    matches IFRT's unspecified sharding. No transfer or resharding occurs.
    Requires OpenXLA; LLVM lowering requires a complete-buffer view with zero
    offset and preserves dynamic extents in the borrowed descriptor.
  }];
  let arguments = (ins ReussirRcArrayType:$array, UnitAttr:$may_donate);
  let results = (outs AnyType:$view);
  let assemblyFormat = [{
    $array attr-dict `:` qualified(type($array)) `->` type($view)
  }];
  let hasVerifier = 1;
}

def ReussirArrayFromIfrtOp
    : ReussirArrayOp<
          "from_ifrt", [AttrSizedOperandSegments,
                        MemoryEffects<[MemRead, MemWrite, MemAlloc]>,
                        DeclareOpInterfaceMethods<TokenAcceptorInterface>]> {
  let summary = "Adopt an IFRT call result into an RC target array";
  let description = [{
    Consumes a result of `ifrt.Call`, `ifrt.CallLoadedExecutable`, or
    `reussir.pjrt.jit_call` in the same block. This must be its only use;
    borrowed arrays cannot be adopted.
    Ownership of the returned buffer handles moves to the new RC array.
    Input/output aliases follow IFRT donation rules: borrowed RC inputs cannot
    be aliased, while donated IFRT-owned inputs may become results.

    Metadata must match as for `array.to_ifrt`. Optional `extents` supply all
    dynamic global dimensions, in dimension order. These are required when any
    dynamic dimension is partitioned: padded local shapes cannot determine the
    logical global shape. Otherwise dimensions may be queried from the result.
    Supplied extents and static dimensions must be compatible with physical
    shard shapes under ceil division. The caller supplies the exact logical
    extents: physical buffers cannot distinguish extents with the same ceiling. Dimension queries may wait for the
    backend. The token supplies only the host RC metadata box; no device
    allocation or data copy occurs. Requires OpenXLA.
  }];
  let arguments = (ins AnyType:$source, Variadic<Index>:$extents,
      Optional<ReussirTokenType>:$token);
  let results = (outs ReussirRcArrayType:$array);
  let assemblyFormat = [{
    $source (`extents` `(` $extents^ `)`)? (`token` `(` $token^ `:` qualified(type($token)) `)`)? attr-dict
    `:` type($source) `->` qualified(type($array))
  }];
  let hasVerifier = 1;
}

def ReussirDeviceArrayExtentOp
    : ReussirArrayOp<"device_extent", [MemoryEffects<[MemRead]>]> {
  let summary = "Read a device array's logical extent";
  let description = [{
    Borrows a device array descriptor and returns the logical size of the
    specified dimension. This is not a physical shard size: padded edge tiles
    retain the original logical extent in the descriptor.
  }];
  let arguments = (ins ReussirRcArrayType:$array, I64Attr:$dimension);
  let results = (outs Index:$extent);
  let assemblyFormat = "$array `[` $dimension `]` attr-dict `:` qualified(type($array))";
  let hasVerifier = 1;
}

def ReussirArrayToDeviceOp
    : ReussirArrayOp<"to_device", [MemoryEffects<[MemRead, MemWrite, MemAlloc]>,
                                  DeclareOpInterfaceMethods<TokenAcceptorInterface>]> {
  let summary = "Upload a host view into an owned target array";
  let description = [{
    Copies a strided host memref to a target array, distributing padded shards
    and replicas across its ordered devices. Shapes and element types must match, except that signless host integers
    may carry signed or unsigned device integers of the same width. Dynamic
    extents are checked at runtime.
    Borrows initialized, immutable host storage until return. The result owns
    its device buffers; no host pointer escapes. Backend errors abort.
    The optional token supplies the host RC descriptor box, not device storage.
  }];
  let arguments = (ins AnyMemRef:$source, Optional<ReussirTokenType>:$token);
  let results = (outs ReussirRcArrayType:$array);
  let assemblyFormat = [{
    $source (`token` `(` $token^ `:` qualified(type($token)) `)`)? attr-dict
    `:` type($source) `->` qualified(type($array))
  }];
  let hasVerifier = 1;
}

def ReussirArrayToHostOp
    : ReussirArrayOp<"to_host", [MemoryEffects<[MemRead, MemWrite]>]> {
  let summary = "Download a target array into existing host storage and wait";
  let description = [{
    Gathers a target array into an exclusive, dense row-major
    host memref, selecting one copy of each replicated tile. Shapes and element types
    must match, with the same signless integer storage rule as to_device.
    Dynamic extents and strides
    are checked at runtime. Borrows the array and destination until completion.
    The destination may be uninitialized; successful return initializes all
    elements. Backend errors abort. This operation does not allocate a host array.
  }];
  let arguments = (ins ReussirRcArrayType:$array, AnyMemRef:$destination);
  let assemblyFormat = [{
    $array `into` $destination attr-dict `:` qualified(type($array)) `,` type($destination)
  }];
  let hasVerifier = 1;
}

def ReussirArrayCreateOp
    : ReussirArrayOp<
          "create", [AttrSizedOperandSegments,
                     DeclareOpInterfaceMethods<LoopLikeOpInterface,
                         ["getLoopInductionVars", "getLoopLowerBounds",
                          "getLoopUpperBounds", "getLoopSteps"]>,
                     DeclareOpInterfaceMethods<TokenAcceptorInterface,
                                               ["buildTokenSize"]>]> {
  let summary = "Create an RC array with an optional element initializer region";
  let description = [{
    Creates a shared array with reference count one. The initializer body
    takes one index per dimension and yields ownership
    of the element for that slot. The body executes in row-major order.
    Extents supply the dynamic dimensions in shape order. An optional token
    provides storage, as for `closure.create`.

    When the body is omitted, only the array header is initialized; the
    payload is left untouched, including when the token reuses existing
    storage. The caller must initialize the payload before reading or
    releasing the array. This form supports destination-passing kernels
    that initialize the elements through a mutable view.

    Target-annotated arrays allocate device storage through the runtime and
    consume a token for the host RC header and handle descriptor only. The
    final decrement releases device storage and returns that metadata token.
    Initializer bodies are unsupported; device operations initialize elements.
  }];
  let arguments = (ins Optional<ReussirTokenType>:$token,
      Variadic<Index>:$extents);
  let results = (outs ReussirRcArrayType:$rcPtr);
  let regions = (region MaxSizedRegion<1>:$body);
  let assemblyFormat = [{
    `extents` `(` $extents `)`
    (`token` `(` $token^ `:` qualified(type($token)) `)`)?
    `:` qualified(type($rcPtr)) (`body` $body^)? attr-dict
  }];
  let hasVerifier = 1;
}

def ReussirArrayInstantiateOp
    : ReussirArrayOp<"instantiate", [AttrSizedOperandSegments,
        DeclareOpInterfaceMethods<TokenAcceptorInterface, ["buildTokenSize"]>]> {
  let summary = "Initialize an RC array header in token storage";
  let description = [{
    Sets the reference count to one and initializes the canonical strided
    header. Like `closure.instantiate`, this is a low-level construction op;
    the caller must initialize the payload before using or releasing the array.
    `skip_rc` preserves the existing count when storage has been reused.
  }];
  let arguments = (ins Optional<ReussirTokenType>:$token, Variadic<Index>:$extents,
                       UnitAttr:$skipRc);
  let results = (outs ReussirRcArrayType:$rcPtr);
  let assemblyFormat = [{
    `(` $token `:` qualified(type($token)) `)`
    `extents` `(` $extents `)` (`skip_rc` $skipRc^)? `:` qualified(type($rcPtr)) attr-dict
  }];
  let builders = [OpBuilder<(ins "RcType":$rcPtr, "mlir::Value":$token,
                               "mlir::ValueRange":$extents), [{
    build($_builder, $_state, rcPtr, token, extents, false);
  }]>];
  let hasVerifier = 1;
}

def ReussirArrayFillPatternOp : ReussirArrayOp<"fill_pattern", []> {
  let summary = "Fill contiguous array storage with a repeated element";
  let description = [{
    Writes `init` into `count` consecutive elements starting at the array
    payload reference. The destination must have room for those elements.
    This performs no ownership acquisition or release; callers must account
    for managed elements separately. A zero count writes nothing.
    Lowers to llvm.experimental.memset.pattern in BasicOpsLowering.
  }];
  let arguments = (ins Arg<ReussirRefType, "array payload", [MemWrite]>:$ref,
                       AnyType:$init, Index:$count);
  let assemblyFormat = [{
    `(` $ref `:` qualified(type($ref)) `)`
    `init` `(` $init `:` type($init) `)` `count` `(` $count `)` attr-dict
  }];
  let hasVerifier = 1;
}

def ReussirArrayProjectOp
    : ReussirArrayOp<
          "project", [DeclareOpInterfaceMethods<MemoryEffectsOpInterface>,
                      DeclareOpInterfaceMethods<ConditionallySpeculatable>]> {
  let summary = "Project the leading dimension of an array view";
  let description = [{
    `reussir.array.project` projects the leading dimension of a strided memref.
    When the remaining element is scalar, the result is a field reference.
    Otherwise, the result is another memref with one fewer dimension.

    Projection follows rank-reducing `memref.subview` layout inference:
    it adds `index * stride[0]` to the offset and drops the leading size and
    stride, preserving known trailing strides and the memory space.

    An index outside the leading extent panics. Convert-to-std uses MLIR value
    bounds to omit the check when it proves `0 <= index < extent`. Otherwise it
    emits a
    non-negative-index check, an unsigned extent comparison, and an `scf.if`,
    with the subview in the
    successful branch and `reussir.panic` in the failure branch. The final
    dimension bridges a rank-zero subview to a reference. Speculation and
    effect-free elimination require a statically proven in-bounds index.
  }];
  let arguments = (ins Arg<AnyType, "array view to project">:$view,
      Arg<Index, "dynamic index">:$index);
  let results = (outs Res<AnyType, "projected lane or subview">:$projected);
  let assemblyFormat = [{
    `(` $view `:` qualified(type($view)) `)` `[` $index `:` type($index) `]`
    `:` qualified(type($projected)) attr-dict
  }];
  let hasVerifier = 1;
}

def ReussirArrayViewOp
    : ReussirArrayOp<
          "view", [DeclareOpInterfaceMethods<MemoryEffectsOpInterface>,
                   DeclareOpInterfaceMethods<ConditionallySpeculatable>]> {
  let summary = "Materialize an array view from an array reference";
  let description = [{
    `reussir.array.view` turns a reference to an inline array payload into a
    statically shaped memref or tensor suitable for downstream bufferization
    and lowering. Static memref descriptor construction is speculatable and
    has no memory effects. Tensor views read the payload, and dynamic memref
    views read the descriptor header; neither is unconditionally speculatable.
  }];
  let arguments = (ins Arg<ReussirRefType, "array reference">:$ref);
  let results = (outs Res<AnyType, "materialized view">:$view);
  let assemblyFormat = [{
    `(` $ref `:` qualified(type($ref)) `)` `:` qualified(type($view)) attr-dict
  }];
  let hasVerifier = 1;
}

def ReussirArrayWithUniqueViewOp : ReussirArrayOp<"with_unique_view", []> {
  let summary =
      "Ensure a unique RC array, expose a mutable view, and run a region";
  let description = [{
    `reussir.array.with_unique_view` makes sure the input RC array is unique,
    clones it when needed, then executes the body region with a mutable view of
    the array payload as a statically shaped memref or tensor.

    The body region must take exactly one matching view argument and terminate
    with `reussir.scf.yield`.
  }];
  let arguments = (ins Arg<ReussirRcArrayType, "array to uniqify">:$array);
  let regions = (region MaxSizedRegion<1>:$body);
  let results = (outs Res<Optional<AnyType>, "body result">:$result);
  let hasCustomAssemblyFormat = 1;
  let hasVerifier = 1;
}

//===----------------------------------------------------------------------===//
// Reussir cell operations
//===----------------------------------------------------------------------===//
class ReussirCellOp<string mnemonic, list<Trait> traits>
    : ReussirOp<"cell."#mnemonic, traits>;

def ReussirCellCreateOp
    : ReussirCellOp<
          "create", [DeclareOpInterfaceMethods<TokenAcceptorInterface>]> {
  let summary = "Create a shared reference-counted cell";
  let description = [{
    `reussir.cell.create` stores `value` in a fresh shared RC cell. The
    allocation token is optional until token instantiation assigns one, and
    must match the complete RC cell box layout when present.
  }];
  let arguments = (ins Arg<AnyType, "initial value">:$value,
      Optional<ReussirTokenType>:$token);
  let results = (outs Res<ReussirRcCellType, "created cell">:$cell);
  let assemblyFormat = [{
    `value` `(` $value `:` type($value) `)`
    oilist (`token` `(` $token `:` type($token) `)`)
    `:` qualified(type($cell)) attr-dict
  }];
  let hasVerifier = 1;
}

def ReussirCellGetOp : ReussirCellOp<"get", []> {
  let summary = "Clone the value stored in a cell";
  let description = [{
    `reussir.cell.get` loads the cell element with clone semantics. Managed
    ownership reachable from the element is acquired before the value is
    returned.

    On an exclusive cell, the access lowers to a branch on the in-use flag:
    when the element is currently moved out into a `reussir.cell.rmw` body,
    the access panics and the result is a poison value on that (unreachable)
    path; otherwise the element is loaded and acquired.

    On a mutex cell, the load and ownership acquisition execute while holding
    the mutex through a `sync.mutex.critical_section` region. On a flatlock
    cell they run inside a `sync.combining_lock.critical_section`, whose body
    may be served by a combining thread: the cloned value returns to the
    caller through a captured stack slot rather than a region result. On an
    rwlock cell they run inside a `sync.rwlock.read_critical_section`:
    concurrent gets share the read lock, and the acquisition only bumps the
    element's own (atomic) counts, never the protected slot.

    On an atomic cell, this is an atomic load. The optional ordering defaults
    to `acquire`; load orderings unsupported by LLVM are rejected. Atomic cell
    elements are arithmetic primitives, so clone ownership is trivial. An
    ordering cannot be attached to a plain, exclusive, or lock-guarded cell
    access.

    The optional `combine_limit` operand is valid only on a flatlock cell. It
    goes to the `sync.combining_lock.critical_section`: the thread that
    becomes the combiner runs at most that many queued critical sections, its
    own included, and 0 acts as 1. Without the operand, the combiner has no
    limit.
  }];
  let arguments = (ins OptionalAttr<AtomicOrdering>:$ordering,
      Arg<ReussirRcCellType, "cell to read">:$cell,
      Optional<I64>:$combine_limit);
  let results = (outs Res<AnyType, "cloned value">:$value);
  let assemblyFormat = [{
    `(` $cell `:` qualified(type($cell)) `)`
    (`ordering` `(` $ordering^ `)`)?
    (`combine_limit` `(` $combine_limit^ `)`)? `:` type($value) attr-dict
  }];
  let hasVerifier = 1;
}

def ReussirCellSetOp : ReussirCellOp<"set", []> {
  let summary = "Replace the value stored in a cell";
  let description = [{
    `reussir.cell.set` drops the old cell element in place and stores `value`.
    It does not acquire or otherwise adjust ownership of the incoming value;
    the caller is responsible for supplying the ownership transferred into the
    cell.

    On an exclusive cell, the access lowers to a branch on the in-use flag
    and panics when the element is currently moved out into a
    `reussir.cell.rmw` body; the replacement is only performed on the
    not-in-use path.

    On a mutex cell, dropping the protected old value and storing the incoming
    replacement execute while holding the mutex through a
    `sync.mutex.critical_section` region. On a flatlock cell they run inside a
    `sync.combining_lock.critical_section`, possibly served by a combining
    thread. On an rwlock cell they run inside a
    `sync.rwlock.write_critical_section`: the replacement mutates the
    protected slot, so it takes the lock exclusively.

    On an atomic cell, this is an atomic store. The optional ordering defaults
    to `release`; store orderings unsupported by LLVM are rejected. No old
    managed value needs to be dropped because atomic cell elements are
    arithmetic primitives. An ordering cannot be attached to a plain,
    exclusive, or lock-guarded cell access.

    The optional `combine_limit` operand is valid only on a flatlock cell. It
    goes to the `sync.combining_lock.critical_section`: the thread that
    becomes the combiner runs at most that many queued critical sections, its
    own included, and 0 acts as 1. Without the operand, the combiner has no
    limit.
  }];
  let arguments = (ins OptionalAttr<AtomicOrdering>:$ordering,
      Arg<AnyType, "replacement value">:$value,
      Arg<ReussirRcCellType, "cell to update">:$cell,
      Optional<I64>:$combine_limit);
  let assemblyFormat = [{
    `(` $value `:` type($value) `,` $cell `:` qualified(type($cell)) `)`
    (`ordering` `(` $ordering^ `)`)?
    (`combine_limit` `(` $combine_limit^ `)`)? attr-dict
  }];
  let hasVerifier = 1;
}

def ReussirCellRmwOp : ReussirCellOp<"rmw", [AttrSizedOperandSegments]> {
  let summary = "Read, transform, and replace a cell value";
  let description = [{
    `reussir.cell.rmw` has two forms.

    The region form moves the current element into its single-block body. The
    body yields the replacement element and may additionally yield one
    operation result. This transfer performs no implicit acquire or drop.

    On an exclusive cell, the region form is the not-in-use arm of a branch on
    the cell's trailing in-use flag. The flag is raised while the body runs,
    so any reentrant access through an alias of the same cell panics instead
    of observing the moved-out element. The flag is cleared after storing the
    replacement.

    On a mutex cell, the region form runs exactly once inside a
    `sync.mutex.critical_section`: the element is moved into the body and the
    yielded replacement is stored back before the lock is released. The held
    lock provides the same exclusive borrow the in-use flag gives an exclusive
    cell, so no flag bookkeeping is involved; a reentrant access through an
    alias of the same cell blocks on the mutex instead of panicking.

    On a flatlock cell, the region form is the same borrow inside a
    `sync.combining_lock.critical_section`. It still runs exactly once, but
    possibly on the combining thread serving the waiter's request; the
    optional output returns to the caller through a captured stack slot. Only
    the region form on a flatlock cell accepts the optional `combine_limit`
    operand. It goes to the `sync.combining_lock.critical_section`: the thread
    that becomes the combiner runs at most that many queued critical
    sections, its own included, and 0 acts as 1. Without the operand, the
    combiner has no limit.

    On an rwlock cell, the region form is the same borrow inside a
    `sync.rwlock.write_critical_section`: storing the replacement mutates the
    protected slot, so the read-modify-write holds the lock exclusively even
    when the body never writes. Read-only transactions that want to share
    the lock use `reussir.cell.rdlock` instead.

    On an atomic cell, the region is a retryable, memory-effect-free
    computation and is committed with compare-exchange. It may run more than
    once under contention; the optional output comes from the successful
    attempt. The direct form instead supplies an `AtomicRMWKindAttr` and an
    operand, returns the old element, and lowers to an LLVM atomic RMW. Both
    atomic forms accept an optional ordering that defaults to `acq_rel`.
    Atomic RMW orderings unsupported by LLVM are rejected, as is any ordering
    on an exclusive or lock-guarded cell; the direct form is atomic-only.

    ```mlir
    %old = reussir.cell.rmw addi(%delta : i64,
        %cell : !reussir.rc<!reussir.cell<i64 atomic> atomic>) -> i64
    ```
  }];
  let arguments = (ins OptionalAttr<AtomicRMWKindAttr>:$kind,
      OptionalAttr<AtomicOrdering>:$ordering,
      Optional<AnyType>:$value,
      Arg<ReussirRcCellType, "cell to update">:$cell,
      Optional<I64>:$combine_limit);
  let results = (outs Res<Optional<AnyType>, "body output">:$output);
  let regions = (region MaxSizedRegion<1>:$body);
  let hasCustomAssemblyFormat = 1;
  let hasVerifier = 1;
}

def ReussirCellCmpXchgOp : ReussirCellOp<"cmpxchg", []> {
  let summary = "Atomic compare-and-exchange on a Cell payload";
  let description = [{
    `reussir.cell.cmpxchg` atomically compares the payload of an atomic Cell
    with `expected` and, on equality, stores `desired`. It returns the observed
    element and a success flag.

    This is the bridge primitive for retry loops crafted at the SCF level: the
    loop-shaped control flow of an atomic read-modify-write is expressed with
    `scf.while` during structured lowering, while this operation stays a
    straight-line LLVM `cmpxchg` for the basic-ops lowering.

    The element must satisfy the same restrictions as an atomic cell element:
    a byte-addressable, power-of-two-width signless integer or floating-point
    primitive. Floating-point elements are compared by their integer bit
    patterns during lowering.

    The optional ordering applies to the successful exchange and defaults to
    `acq_rel`; the failed comparison always observes with `monotonic`
    ordering. Read-modify-write orderings unsupported by LLVM are rejected.

    A `weak` exchange may fail spuriously (the success flag is false even
    though the observed element equals the expected one), letting LLVM emit
    LL/SC sequences without a nested loop where beneficial. Callers inside a
    retry loop — such as the rmw expansion — should therefore request `weak`.
  }];
  let arguments = (ins OptionalAttr<AtomicOrdering>:$ordering, UnitAttr:$weak,
      Arg<AnyType, "expected element">:$expected,
      Arg<AnyType, "replacement element">:$desired,
      Arg<ReussirRcType, "atomic cell to exchange", [MemRead, MemWrite]>:$cell);
  let results = (outs Res<AnyType, "observed element">:$observed,
      Res<I1, "success flag">:$success);
  let assemblyFormat = [{
    `(` $expected `:` type($expected) `,` $desired `:` type($desired) `,`
    $cell `:` qualified(type($cell)) `)` (`weak` $weak^)?
    (`ordering` `(` $ordering^ `)`)? `:` type($observed) `,` type($success)
    attr-dict
  }];
  let hasVerifier = 1;
}

def ReussirCellRdlockOp : ReussirCellOp<"rdlock", []> {
  let summary = "Run a read transaction over an rwlock cell";
  let description = [{
    `reussir.cell.rdlock` executes its single-block body inside a
    `sync.rwlock.read_critical_section` over an rwlock cell: a longer read
    transaction that shares the lock with concurrent gets and other read
    transactions instead of serializing behind the write lock. Only rwlock
    cells are accepted — every other lock kind reads through its exclusive
    critical section via `cell.get`/`cell.rmw`.

    Unlike `reussir.cell.rmw`, the body does not borrow the element. The
    element is cloned into the body — loaded and acquired exactly like
    `reussir.cell.get` (safe under the shared lock: the acquisition bumps the
    element's own atomic counts, never the protected slot) — and the cell
    keeps its element untouched. The body owns the clone and must consume it.
    Nothing is stored back: the body terminates with `reussir.scf.yield`,
    which carries only the optional operation result.

    ```mlir
    %len = reussir.cell.rdlock(%cell : !reussir.rc<!reussir.cell<!inner rwlock> atomic>) -> i64 {
      ^bb0(%value: !inner):
        %len = func.call @inspect(%value) : (!inner) -> i64
        reussir.scf.yield %len : i64
    }
    ```
  }];
  let arguments = (ins Arg<ReussirRcCellType, "cell to read">:$cell);
  let results = (outs Res<Optional<AnyType>, "body output">:$output);
  let regions = (region SizedRegion<1>:$body);
  let assemblyFormat = [{
    `(` $cell `:` qualified(type($cell)) `)` (`->` type($output)^)?
    $body attr-dict
  }];
  let hasVerifier = 1;
}

def ReussirCellInUseOp : ReussirCellOp<"in_use", []> {
  let summary = "Observe whether an exclusive cell is currently in use";
  let description = [{
    `reussir.cell.in_use` loads the trailing in-use flag of an exclusive
    cell. It returns true while the cell element is moved out into an active
    `reussir.cell.rmw` body, letting front ends implement checked access
    instead of panicking.
  }];
  let arguments =
      (ins Arg<ReussirRcCellType, "cell to query", [MemRead]>:$cell);
  let results = (outs Res<I1, "whether the cell is in use">:$inUse);
  let assemblyFormat = [{
    `(` $cell `:` qualified(type($cell)) `)` `:` type($inUse) attr-dict
  }];
  let hasVerifier = 1;
}

def ReussirCellStorePayloadOp : ReussirCellOp<"store_payload", []> {
  let summary = "Store a plain or exclusive Cell payload after establishing access";
  let description = [{
    This low-level lowering operation stores a value into a plain or exclusive
    Cell through its shared RC handle. It supports payloads that
    are not memref elements, without granting mutable access to arbitrary
    ordinary references or introducing regional field capability.

    The caller must establish access first, including the in-use check for an
    exclusive Cell, and handle the old payload's ownership. This operation
    neither checks the flag nor acquires or drops a value. It lowers directly
    to a store and introduces no immutable temporary. Atomic and lock-guarded
    Cells are rejected; their dedicated accesses remain required.
  }];
  let arguments = (ins Arg<AnyType, "payload to store">:$value,
      Arg<ReussirRcType, "shared RC handle to a plain or exclusive Cell",
          [MemWrite]>:$cell);
  let assemblyFormat = [{
    `(` $value `:` type($value) `,` $cell `:` qualified(type($cell)) `)` attr-dict
  }];
  let hasVerifier = 1;
}

def ReussirCellYieldOp
    : ReussirCellOp<"yield", [Pure, ReturnLike, Terminator,
                              ParentOneOf<["::reussir::ReussirCellRmwOp"]>]> {
  let summary = "Yield a replacement and optional output from cell.rmw";
  let arguments = (ins Arg<AnyType, "replacement value">:$newValue,
      Arg<Optional<AnyType>, "optional operation output">:$output);
  let assemblyFormat = [{
    `(` $newValue `:` type($newValue) `)`
    (`output` `(` $output^ `:` type($output) `)`)? attr-dict
  }];
  let hasVerifier = 1;
}

//===----------------------------------------------------------------------===//
// Reussir reference operations
//===----------------------------------------------------------------------===//
class ReussirReferenceOp<string mnemonic, list<Trait> traits>
    : ReussirOp<"ref."#mnemonic, traits>;

def ReussirRefProjectOp : ReussirReferenceOp<"project", [Pure]> {
  let summary = "Project a reference";
  let description = [{
    `reussir.ref.project` projects a reference. This is effectively a GEP 
    operation without the complication of self indexing at the first level.
    Similar to borrowing, the projected reference will inherit the capability 
    from the original reference.

    ```mlir
    !struct = !reussir.record<compound "foo" {i64, i64}>
    func.func @project_func(%ref : !reussir.ref<!struct>) {
      %field = reussir.ref.project (%ref : !reussir.ref<!struct>) [0] : !reussir.ref<i64>
      %field2 = reussir.ref.project (%ref : !reussir.ref<!struct>) [1] : !reussir.ref<i64>
      func.return
    }
    ```

    Notice that the projected type must match, which may be affected by the capability.
    For example, for field capability member under a rigid reference, the projected type
    is a nullable rigid rc pointer.

    ```mlir
    !struct = !reussir.record<compound "foo" {i64, field i64}>
    !nullable_rc = !reussir.nullable<!reussir.rc<i64 rigid>>
    %rc_field = reussir.ref.project (%ref : !reussir.ref<!struct rigid>) [1] 
      : !reussir.ref<!nullable_rc rigid>
    ```
  }];

  let arguments = (ins Arg<ReussirRefType, "reference to project">:$ref,
      Arg<IndexAttr, "index">:$index);
  let results = (outs Res<ReussirRefType, "projected reference">:$projected);

  let assemblyFormat = [{
    `(` $ref `:` qualified(type($ref)) `)` `[` $index `]` `:` qualified(type($projected)) attr-dict
  }];

  let hasVerifier = 1;
}

def ReussirRefSpilledOp : ReussirReferenceOp<"spilled", []> {
  let summary = "Spill a value to stack allocation";
  let description = [{
    `reussir.ref.spilled` spills a value to a stack allocation, which can be
    used to pass values between regions or functions. This also gives user
    the power to project inner fields from a compound value. 
    
    The result reference must have unspecified capability.
  }];
  let arguments = (ins Arg<AnyType, "value to spill">:$value);
  let results =
      (outs Res<ReussirRefType, "spilled reference",
                [MemAlloc<AutomaticAllocationScopeResource>,
                 MemWrite]>:$spilled);
  let assemblyFormat = [{
    `(` $value `:` type($value) `)` `:` qualified(type($spilled)) attr-dict
  }];
  let hasVerifier = 1;
}

def ReussirRefToMemrefOp : ReussirReferenceOp<"to_memref", [Pure]> {
  let summary = "Materialize a zero-rank memref view from a reference";
  let description = [{
    `reussir.ref.to_memref` turns a reference into a zero-rank memref view over
    the same payload. This is intended as a bridge to dialects that operate on
    memrefs, such as synchronization primitives that expect `memref<T>`. For a
    mutex cell reference, the view exposes its physical
    `memref<!sync.mutex<T>>` storage.
  }];

  let arguments = (ins Arg<ReussirRefType, "reference to bridge">:$ref);
  let results = (outs Res<AnyType, "zero-rank memref view">:$view);
  let assemblyFormat = [{
    `(` $ref `:` qualified(type($ref)) `)` `:` qualified(type($view)) attr-dict
  }];
  let hasVerifier = 1;
}

def ReussirRefFromMemrefOp : ReussirReferenceOp<"from_memref", [Pure]> {
  let summary = "Recover a reference from a zero-rank memref view";
  let description = [{
    `reussir.ref.from_memref` bridges a zero-rank memref view back to a
    reference over the same payload. Together with `reussir.ref.to_memref`,
    this provides a round-trip bridge between Reussir references and
    `memref<T>` values.
  }];

  let arguments = (ins Arg<AnyType, "zero-rank memref view">:$view);
  let results = (outs Res<ReussirRefType, "bridged reference">:$ref);
  let assemblyFormat = [{
    `(` $view `:` qualified(type($view)) `)` `:` qualified(type($ref)) attr-dict
  }];
  let hasVerifier = 1;
}

def ReussirRefLoadOp : ReussirReferenceOp<"load", []> {
  let summary = "Load a reference";
  let description = [{
    `reussir.ref.load` loads a reference.
  }];

  let arguments = (ins Arg<ReussirRefType, "reference to load",
      [MemRead]>:$ref,
      UnitAttr:$invariant_group);
  let results = (outs Res<AnyType, "loaded value">:$value);

  let assemblyFormat = [{
    `(` $ref `:` qualified(type($ref)) `)` (`invariant_group` $invariant_group^)?
    `:` type($value) attr-dict
  }];
  let hasVerifier = 1;
}

def ReussirRefStoreOp : ReussirReferenceOp<"store", []> {
  let summary = "Store a value to a reference";
  let description = [{
    `reussir.ref.store` stores a value to a reference. Target reference must have
    regional field capability. Cell and array writes use memory views instead.
  }];
  let arguments = (ins Arg<ReussirRefType, "reference to store",
      [MemWrite]>:$ref,
      Arg<AnyType, "value to store">:$value);
  let assemblyFormat = [{
    `(` $ref `:` qualified(type($ref)) `)` `(` $value `:` type($value) `)` attr-dict
  }];
  let hasVerifier = 1;
}

def ReussirRefDropOp
    : ReussirReferenceOp<"drop",
                         [DeclareOpInterfaceMethods<SymbolUserOpInterface>,
                          MemoryEffects<[MemRead, MemWrite, MemFree]>]> {
  let summary = "Drop a reference";
  let description = [{
    `reussir.ref.drop` destructs the element behind the reference in place.
    
    For outlined version, the optimizer will not attempt to inline the drop operation
    for sub-elements.

    If the reference if of flex capability, the drop operation will skip the destruction
    of elements with field capability.

    When variant is specified, the inner element must be a variant record type and
    the index must be inbound.

    `cleanup(@hook, ...)` declares the FFI hooks reachable through this drop.
  }];
  let arguments = (ins Arg<ReussirRefType, "reference to drop">:$ref,
      UnitAttr:$inlined, OptionalAttr<IndexAttr>:$variant,
      OptionalAttr<FlatSymbolRefArrayAttr>:$cleanup);

  let assemblyFormat = [{
    `(` $ref `:` qualified(type($ref)) `)` 
    oilist (
      `inlined` $inlined  | 
      `variant` `[` $variant `]`
    )
    custom<Cleanup>($cleanup) attr-dict
  }];

  let builders = [OpBuilder<(ins "mlir::Value":$ref,
      CArg<"bool", "false">:$inlined,
      CArg<"mlir::IntegerAttr", "{}">:$variant), [{
      return build($_builder, $_state, ref, inlined, variant,
                   collectCleanupHooks($_builder, ref.getType()));
    }]>];

  let hasVerifier = 1;
}

def ReussirRcDeferOp : ReussirOp<"rc.defer", [
    DeclareOpInterfaceMethods<SymbolUserOpInterface>]> {
  let summary = "Transfer a dead shared box to the pending drop stack";
  let description = [{
    Transfers a dead box to `release`; it does not decrement
    the reference count. The RC type must have shared capability. The caller
    must keep the box alive until release and relinquish access to it: eligible
    box headers may store pending links. The callback accepts the box's exact
    type, returns nothing, and must not depend on its reference count.

    Inside a destruction scope, release is deferred in LIFO order. Outside one,
    release and its pending work complete before returning.

    ```mlir
    reussir.rc.defer @release_box(%box : !reussir.rc<i64>)
    ```
  }];
  let arguments = (ins FlatSymbolRefAttr:$release, ReussirRcType:$box);
  let assemblyFormat =
      "$release `(` $box `:` qualified(type($box)) `)` attr-dict";
}

class ReussirDropCallbackOp<string name> : ReussirOp<"drop." # name, [
    DeclareOpInterfaceMethods<SymbolUserOpInterface>]> {
  let arguments = (ins FlatSymbolRefAttr:$callee, AnyType:$object);
  let assemblyFormat =
      "$callee `(` $object `:` qualified(type($object)) `)` attr-dict";
}

def ReussirDropDeferOp : ReussirDropCallbackOp<"defer"> {
  let summary = "Defer a release without changing its object's storage";
  let description = [{
    Queues `callee(object)` in the active destruction scope, without using the
    object's storage for pending links. Newer work runs before older work.
    Outside a scope, starts one and completes the release and its pending work.
    The reference or RC pointer must remain valid until the callback runs;
    the callback takes its exact type and returns nothing.

    ```mlir
    reussir.drop.defer @release(%object : !reussir.ref<i64>)
    ```
  }];
}

def ReussirDropJoinOp : ReussirDropCallbackOp<"join"> {
  let summary = "Join the active drop context, or run to completion outside one";
  let description = [{
    Invokes `callee(object)` immediately. In an active destruction scope, any
    work it defers joins that scope and need not complete before this operation
    returns. Outside a scope, creates one and drains it before returning.
    Internal foreign release bridges use this to avoid nested drains.
    The callback takes the object's exact reference or RC type and returns
    nothing; storage needed by deferred work must remain alive until it runs.

    ```mlir
    reussir.drop.join @release(%object : !reussir.ref<i64>)
    ```
  }];
}

def ReussirDropRunOp : ReussirDropCallbackOp<"run"> {
  let summary = "Run a release and complete its pending drops before returning";
  let description = [{
    Creates a destruction scope, invokes `callee(object)`, and drains work
    queued in that scope before returning. If a scope already exists, its
    earlier pending work is suspended and resumed after this nested scope.
    The callback takes the object's exact reference or RC type and returns
    nothing. The object must be valid for the callback, and storage needed by
    deferred work must remain alive until that work completes.

    ```mlir
    reussir.drop.run @release(%object : !reussir.ref<i64>)
    ```
  }];
}

def ReussirDropDeferIndexedOp : ReussirOp<"drop.defer_indexed", [
    DeclareOpInterfaceMethods<SymbolUserOpInterface>]> {
  let summary = "Defer an indexed release step";
  let description = [{
    Queues `callee(object, index)` in the active destruction scope. The callback
    takes the object's exact reference or RC type followed by `index`, and
    returns nothing. The object must remain valid until the callback runs.
    Without an active scope, creates one and drains it before returning.

    An array cleanup can queue its next index before queuing a child's release:
    LIFO execution finishes the child's work before resuming the array. Each
    callback runs once; further steps must be queued explicitly.

    ```mlir
    reussir.drop.defer_indexed @release_element(%array : !reussir.ref<i64>, %next)
    ```
  }];
  let arguments = (ins FlatSymbolRefAttr:$callee, AnyType:$object, Index:$index);
  let assemblyFormat =
      "$callee `(` $object `:` qualified(type($object)) `,` $index `)` attr-dict";
}

def ReussirRefAcquireOp
    : ReussirReferenceOp<"acquire", [MemoryEffects<[MemRead, MemWrite]>]> {
  let summary = "Acquire ownership of a reference";
  let description = [{
    `reussir.ref.acquire` acquires ownership of the element behind the reference
    in place. This increments reference counts for all RC pointers reachable
    from the reference by `delta`, which defaults to one. Delta must be
    non-negative and each resulting reference count must fit its representation.

    This is the dual of `reussir.ref.drop`. Where drop destructs, acquire
    increments ownership.

    For outlined version, the optimizer will not attempt to inline the acquire
    operation for sub-elements.

    When variant is specified, the inner element must be a variant record type and
    the index must be inbound.
  }];
  let arguments = (ins Arg<ReussirRefType, "reference to acquire">:$ref,
      UnitAttr:$inlined, OptionalAttr<IndexAttr>:$variant, Optional<Index>:$delta);

  let assemblyFormat = [{
    `(` $ref `:` qualified(type($ref)) `)`
    oilist (
      `inlined` $inlined  |
      `variant` `[` $variant `]` |
      `by` $delta
    )
    attr-dict
  }];

  let builders = [OpBuilder<(ins "mlir::Value":$ref), [{
      return build($_builder, $_state, ref, false, nullptr, mlir::Value{});
    }]>, OpBuilder<(ins "mlir::Value":$ref, "bool":$inlined,
                        "mlir::IntegerAttr":$variant), [{
      build($_builder, $_state, ref, inlined, variant, mlir::Value{});
    }]>];

  let extraClassDeclaration = [{ bool isSingleAcquire(); }];
  let hasVerifier = 1;
}

def ReussirRefDiffOp : ReussirReferenceOp<"diff", [Pure]> {
  let summary = "Compute difference between two reference pointers";
  let description = [{
    `reussir.ref.diff` computes the difference (target - base) between two refernece pointers.
  }];
  let arguments = (ins Arg<ReussirRefType, "base reference">:$base,
      Arg<ReussirRefType, "target reference">:$target);
  let results = (outs Res<Index, "difference">:$difference);
  let assemblyFormat = [{
    $base `,` $target `:` functional-type(operands, results) attr-dict
  }];
}

def ReussirRefCmpOp : ReussirReferenceOp<"cmp", [Pure]> {
  let summary = "Compare the address numeric value of two references";
  let description = [{
    `reussir.ref.cmp` computes the difference (target - base) between two refernece pointers.
  }];
  let arguments = (ins Arith_CmpIPredicateAttr:$predicate,
      Arg<ReussirRefType, "left-hand side">:$lhs,
      Arg<ReussirRefType, "right-hand side">:$rhs);
  let results = (outs Res<I1, "compare result">:$flag);
  let assemblyFormat = [{
    $predicate $lhs `,` $rhs `:` functional-type(operands, results) attr-dict
  }];
}

def ReussirRefMemcpyOp : ReussirReferenceOp<"memcpy", []> {
  let summary = "Non-overlapping memory copy between two references";
  let description = [{
    `reussir.ref.memcpy` performs a non-overlapping memory copy from the source
    reference to the destination reference. The element types of both references
    must be identical.

    This is a low-level operation that does not perform any reference counting
    or ownership transfer. It simply copies the bytes from source to destination.
  }];
  let arguments = (ins Arg<ReussirRefType, "source reference",
      [MemRead]>:$src,
      Arg<ReussirRefType, "destination reference", [MemWrite]>:$dst);
  let assemblyFormat = [{
    $src `to` $dst `:` type($src) `to` type($dst) attr-dict
  }];
  let hasVerifier = 1;
}

//===----------------------------------------------------------------------===//
// Reussir Region Operations
//===----------------------------------------------------------------------===//
class ReussirRegionOp<string mnemonic, list<Trait> traits>
    : ReussirOp<"region."#mnemonic, traits>;

def ReussirRegionRunOp
    : ReussirRegionOp<
          "run", [DeclareOpInterfaceMethods<RegionBranchOpInterface,
                      ["getSuccessorInputs", "getRegionInvocationBounds"]>]> {
  let summary = "Execute a region";
  let description = [{
    `reussir.region.run` executes a region. The inner region must accepts one 
    argument, which is of !reussir.region type. The inner region can optionally
    yield a flex value which will be freezed to rigid counterpart after the 
    region execution.

    `reussir.region.run` operation cannot be nested in the same function.
  }];
  let results = (outs Res<Optional<AnyType>, "result of the region">:$result);
  let regions = (region SizedRegion<1>:$body);
  let assemblyFormat = [{
    (`->` type($result)^)? ($body^)? attr-dict 
  }];
  let hasVerifier = 1;
}

def ReussirRegionYieldOp
    : ReussirRegionOp<
          "yield", [Pure, Terminator,
                    DeclareOpInterfaceMethods<RegionBranchTerminatorOpInterface,
                                              ["getMutableSuccessorOperands"]>,
                    ParentOneOf<["::reussir::ReussirRegionRunOp"]>]> {
  let summary = "Yield a value from a region";
  let description = [{
    `reussir.region.yield` yields a value from a region.
  }];
  let arguments = (ins Arg<Optional<AnyType>, "value to yield">:$value);
  let assemblyFormat = [{
    ( $value^ `:` type($value) )? attr-dict
  }];
  let hasVerifier = 1;
}

def ReussirRegionVTableOp
    : ReussirRegionOp<"vtable", [Symbol, DeclareOpInterfaceMethods<
                                             SymbolUserOpInterface>]> {
  let summary = "Create a vtable for a region";
  let description = [{
    `reussir.region.vtable` creates a vtable for objects managed via flex/rigid
    reference. The vtable contains the drop functions and the layout of the object.
    ```rust
    #[repr(C)]
    pub struct VTable {
      pub drop: Option<unsafe extern "C" fn(*mut u8)>,
      pub scan_count: usize,
      pub scan_offsets: *const usize,
      pub size: usize,
      pub alignment: usize,
    }
    ```
    The size and alignment includes the header of the object.
    ```rust
    #[repr(C)]
    struct Header {
        status: PackedStatus,
        next: *mut Self,
        vtable: *mut VTable,
    }
    ```
    Similarly, all offsets are relative to the header start (not the object start).
  }];
  let arguments = (ins SymbolNameAttr:$sym_name, TypeAttr:$type,
      OptionalAttr<FlatSymbolRefAttr>:$drop);
  let assemblyFormat = [{
    $sym_name `{`
      `type` `(` $type `)`
      ( `drop` `(` $drop^ `)` )?
    `}` attr-dict
  }];
}

// The following are intermediate placeholder operations for high-level
// constructs that should be lowered before code generation.
def ReussirRegionCreateOp : ReussirRegionOp<"create", []> {
  let summary = "Create a region";
  let description = [{
    `reussir.region.create` creates a region. This is just a alloca operation
    for a pointer type.
  }];
  let results = (outs Res<ReussirRegionType, "created region",
      [MemAlloc<AutomaticAllocationScopeResource>]>:$region);
  let assemblyFormat = [{
    `:` qualified(type($region)) attr-dict
  }];
}

def ReussirRegionCleanupOp
    : ReussirRegionOp<"cleanup",
                      [MemoryEffects<[MemRead, MemWrite, MemFree]>]> {
  let summary = "Cleanup a region";
  let description = [{
    `reussir.region.cleanup` cleans up a region. This is a placeholder for
    runtime function call to cleanup the region.
  }];
  let arguments = (ins Arg<ReussirRegionType, "region to cleanup">:$region);
  let assemblyFormat = [{
    `(` $region `:` type($region) `)` attr-dict
  }];
}

//===----------------------------------------------------------------------===//
// Reussir Scf Placeholder Operations
//===----------------------------------------------------------------------===//

class ReussirScfOp<string mnemonic, list<Trait> traits>
    : ReussirOp<"scf."#mnemonic, traits>;

def ReussirScfYieldOp
    : ReussirScfOp<
          "yield", [Pure, ReturnLike, Terminator,
                    ParentOneOf<["::reussir::ReussirNullableDispatchOp",
                                 "::reussir::ReussirRecordDispatchOp",
                                 "::reussir::ReussirArrayWithUniqueViewOp",
                                 "::reussir::ReussirArrayCreateOp",
                                 "::reussir::ReussirCellRdlockOp"]>]> {
  let summary = "Yield a value from a scf operation";
  let description = [{
    `reussir.scf.yield` terminates a high-level structured control flow operation.
  }];
  let arguments = (ins Arg<Optional<AnyType>, "value to yield">:$value);
  let assemblyFormat = [{
    ( $value^ `:` type($value) )? attr-dict
  }];
  let hasVerifier = 1;
}

//===----------------------------------------------------------------------===//
// Reussir Closure Operations
//===----------------------------------------------------------------------===//

class ReussirClosureOp<string mnemonic, list<Trait> traits>
    : ReussirOp<"closure."#mnemonic, traits>;

def ReussirClosureCreateOp
    : ReussirClosureOp<
          "create", [IsolatedFromAbove,
                     DeclareOpInterfaceMethods<SymbolUserOpInterface>,
                     DeclareOpInterfaceMethods<TokenAcceptorInterface>]> {
  let summary = "Create a closure";
  let description = [{
    `reussir.closure.create` creates a closure. 
    A closure is always wrapped in an rc pointer.

    The operation takes two form, either inlined or outlined. An optional token
    can be provided in both cases. When provided, the token shall match the layout
    of a RcBox with ClosureHeader and Payload, where the payload is the space for
    all arguments. This allows a closure to be partially applied.

    For the inlined form, the body region is required. The body region must 
    accept a list of arguments, each of which matches one of the closure 
    argument in order. If the closure has a return value, the body region must yield
    a single value, which is the result of the closure. No outlinedVtable shall be supplied.

    ```mlir
    !closure = reussir.closure.create
      token (%token : !reussir.token<...>) {
        ^bb(%arg0 : i64, %arg1 : i64):
          %result = arith.addi %arg0, %arg1 : i64
          reussir.region.yield %result : i64
      }
    ```

    For the outlined form, outlinedVtable is required. No region is allowed.
    Target vtable shall present as a vtable operation within the same module and
    the vtable shall match the signature of the closure.
    
    A closure looks like the following:
    ```c++
    struct Closure {
      size_t refcnt;
      void* vtable;
      size_t cursor;
      // trailing payload
    }
    ```
    When applying a new argument of type T. We first align the cursor to T's alignment
    , store the argument at the (ptr + aligned cursor) address, and then
    bump the cursor by T's size.

    Before each application, we check if the closure has a single reference. If so, 
    we do the operation inplace. Otherwise, we create a new closure using the clone
    function inside the vtable.

    Each evaluation of the closure consumes one reference.

    The clone operation takes both the closure pointer, the cursor, and the new storage. It consists
    of several if statements:

    ```c++
    if (cursor > offsetof(Closure, payload[0])) {
      // clone payload[0]
    } 

    if (cursor > offsetof(Closure, payload[1])) {
      // clone payload[1]
    } 

    if (cursor > offsetof(Closure, payload[2])) {
      // clone payload[2]
    } 

    // ...
    ```

    Similarly, the drop operation consists of if protected drop functions.
  }];
  let arguments = (ins Optional<ReussirTokenType>:$token,
      OptionalAttr<FlatSymbolRefAttr>:$vtable);
  let regions = (region MaxSizedRegion<1>:$body);
  let results = (outs Res<RcClosureType, "created closure">:$closure);

  let hasCustomAssemblyFormat = 1;

  let extraClassDeclaration = [{
    // empty region while function vtable presents
    bool isOutlined();
    // non-empty region while vtable does not present
    bool isInlined();
    // get the payload box for the closure
    ::reussir::ClosureBoxType getClosureBoxType();
    ::reussir::RcBoxType getRcClosureBoxType();
  }];

  let hasVerifier = 1;
}

def ReussirClosureYieldOp
    : ReussirClosureOp<
          "yield", [Pure, ReturnLike, Terminator,
                    ParentOneOf<["::reussir::ReussirClosureCreateOp"]>]> {
  let summary = "Yield from a closure";
  let description = [{
    `reussir.closure.yield` yields from a closure.

    If the closure has a return value, the body region must yield
    a single value, which is the result of the closure. If the closure has no return
    value, the body region must not yield any value.
  }];
  let arguments = (ins Optional<AnyType>:$value);
  let assemblyFormat = [{
    ( $value^ `:` type($value) )? attr-dict
  }];
  let hasVerifier = 1;
}

def ReussirClosureVtableOp
    : ReussirClosureOp<"vtable", [Symbol, DeclareOpInterfaceMethods<
                                              SymbolUserOpInterface>]> {
  let summary = "Create a vtable";
  let description = [{
    `reussir.closure.vtable` creates a vtable for closures. The VTable is in charge of
    record the function pointer and corresponding drop and clone functions.
  }];
  let arguments = (ins SymbolNameAttr:$sym_name, FlatSymbolRefAttr:$func,
      FlatSymbolRefAttr:$drop, FlatSymbolRefAttr:$clone);

  let assemblyFormat = [{
    $sym_name `{`
      `func` `(` $func `)`
      `drop` `(` $drop `)` 
      `clone` `(` $clone `)` 
    `}` attr-dict
  }];
}

def ReussirClosureApplyOp : ReussirClosureOp<"apply", []> {
  let summary = "Apply a closure";
  let description = [{
    `reussir.closure.apply` applies an argument to a closure.
    Notice that apply operation does not evaluate the closure.
    It is only to supply arguments to the closure.

    The closure must have input arguments in its list and the supplied value type 
    must match the type of the argument.

    The output closure is a new closure with one less argument.

    ```mlir
    %closure = reussir.closure.apply (%arg : i64) to (%closure : !reussir.closure<(i64) -> i64>)
       : !reussir.closure<() -> i64>
    ```
  }];
  let hasVerifier = 1;
  let arguments = (ins Arg<AnyType, "argument to apply">:$arg,
      Arg<RcClosureType, "closure to apply">:$closure);
  let results = (outs Res<RcClosureType, "applied closure">:$applied);
  let assemblyFormat = [{
    `(` $arg `:` type($arg) `)` `to` `(` $closure `:` qualified(type($closure)) `)`
    `:` qualified(type($applied)) attr-dict
  }];
}

def ReussirClosureEvalOp : ReussirClosureOp<"eval", []> {
  let summary = "Evaluate a closure";
  let description = [{
    `reussir.closure.eval` evaluates a closure.

    Without `with` arguments, the operation takes a fully applied closure and
    evaluates it. The output is the result of the closure if exists.

    With `with` arguments, the operation is the FUSED form of apply-then-eval:
    the arguments must match the closure's remaining input types exactly, and
    the operation behaves as one `closure.uniqify` followed by one
    `closure.apply` per argument followed by the plain eval — i.e. a single
    uniqueness resolution for the whole pack instead of one per application
    (ConvertToSTD expands it exactly so). The fused form is produced
    by `reussir-closure-beta-reduction`, which folds single-use
    uniqify/apply chains into the pack; like the plain form it CONSUMES the
    closure and its argument pack, so argument ownership needs no special
    handling.

    ```mlir
    %r = reussir.closure.eval (%f : !reussir.rc<!reussir.closure<(i32, i32) -> i32>>)
      with (%a, %b : i32, i32) : i32
    ```
  }];
  let arguments = (ins Arg<RcClosureType, "closure to evaluate">:$closure,
      Variadic<AnyType>:$args);
  let results = (outs Res<Optional<AnyType>, "result of the closure">:$result);
  let assemblyFormat = [{
    `(` $closure `:` qualified(type($closure)) `)`
    (`with` `(` $args^ `:` type($args) `)`)?
    (`:` qualified(type($result))^)? attr-dict
  }];
  let hasVerifier = 1;
}

def ReussirClosureUniqifyOp : ReussirClosureOp<"uniqify", []> {
  let summary = "Make a unique closure from a closure";
  let description = [{
    `reussir.closure.uniqify` makes sure a unique closure from a closure.

    This is a SCF operation that will expand into rc.is_unique operation guarded
    scf if-else statement. If the original value is unique, the operation will
    call the clone operation.
  }];
  let arguments = (ins Arg<RcClosureType, "closure to specialize">:$closure);
  let results = (outs Res<RcClosureType, "specialized closure">:$uniqified);
  let assemblyFormat = [{
    `(` $closure `:` qualified(type($closure)) `)` `:` qualified(type($uniqified)) attr-dict
  }];
  let hasVerifier = 1;
}

def ReussirClosureCloneOp : ReussirClosureOp<"clone", []> {
  let summary = "Clone a closure";
  let description = [{
    `reussir.closure.clone` clones a closure.

    Since we typically have no way to understand the full closure, the memory layout
    and other configuration related operations are handled inside the vtable clone operation.
    This call just lowers into a function call to the clone operation via vtable.
  }];
  let arguments = (ins Arg<RcClosureType, "closure to clone">:$closure);
  let results = (outs Res<RcClosureType, "cloned closure">:$cloned);
  let assemblyFormat = [{
    `(` $closure `:` qualified(type($closure)) `)` `:` qualified(type($cloned)) 
    attr-dict
  }];
  let hasVerifier = 1;
}

def ReussirClosureWpdTestOp : ReussirClosureOp<"wpd_test", []> {
  let summary = "Assert a whole-program-devirtualization type id of a vtable";
  let description = [{
    `reussir.closure.wpd_test` asserts that `vtable` (a lowered pointer to a
    closure vtable global) carries the whole-program-devirtualization type id
    `id` — see `ClosureWpd.h` and *agentic-note*: design-closure-wpd for the id
    scheme (one id per closure return type).

    The op is created by the closure dispatch conversion patterns (when the
    basic-ops lowering ran with `closure-wpd`) directly on the loaded vtable
    pointer the indirect slot call hangs off. Testing that exact SSA value is
    load-bearing: `WholeProgramDevirt` discovers devirtualizable calls by a
    pure def-use walk from the tested pointer (constant-offset GEPs → load →
    call), so no pipeline help is needed to connect the assertion to the
    call. The op then survives conversion untouched — the LLVM dialect can
    express neither `!type` metadata nor the metadata-string operand of
    `llvm.type.test` — and the Reussir dialect's LLVM translation interface
    lowers it to `llvm.type.test(%vtable, !"id")` + `llvm.assume` during
    `translateModuleToLLVMIR`.
  }];
  let arguments = (ins Arg<AnyType, "lowered pointer to the vtable">:$vtable,
      StrAttr:$id);
  let assemblyFormat = [{
    `(` $vtable `:` type($vtable) `)` `id` `(` $id `)` attr-dict
  }];
}

def ReussirClosureInspectPayloadOp
    : ReussirClosureOp<"inspect_payload", [Pure]> {
  let summary = "Inspect closure payload";
  let description = [{
    `reussir.closure.inspect_payload` serves as an low-level intermediate operation
    that achieves the conversion from ClosureBox reference to subfield reference.
  }];
  let arguments = (ins IndexAttr:$payloadIndex,
      Arg<ReussirClosureBoxRefType, "reference to closure box">:$closureBoxRef);
  let results = (outs Res<ReussirRefType, "subfield reference">:$payloadRef);
  let assemblyFormat = [{
    `[` $payloadIndex `]` `(` $closureBoxRef `)` `:` 
    functional-type(operands, results) attr-dict
  }];
  let hasVerifier = 1;
}

def ReussirClosureCursorOp : ReussirClosureOp<"cursor", []> {
  let summary = "Extract cursor pointer as a reference to i8";
  let description = [{
    `reussir.closure.cursor` operation extracts the cursor pointer from the
    closure box pointer as an i8 reference.
  }];
  let arguments = (ins IndexAttr:$payloadIndex,
      Arg<ReussirClosureBoxRefType, "reference to closure box",
          [MemRead]>:$closureBoxRef);
  let results = (outs Res<ReussirRefType, "i8 reference">:$cursor);
  let assemblyFormat = [{
   `(` $closureBoxRef `:` qualified(type($closureBoxRef)) `)` `:`
    qualified(type($cursor)) attr-dict
  }];
  let hasVerifier = 1;
}

def ReussirClosureInstantiateOp : ReussirClosureOp<"instantiate", []> {
  let summary = "Instantiate a token into an Rc wrapped closure box";
  let description = [{
    `reussir.closure.instantiate` operation instantiate a token into a special
    RC-wrapped payload box and setting the refcnt to 1.
  }];
  let arguments =
      (ins Arg<ReussirTokenType, "source token", [MemWrite]>:$token);
  let results =
      (outs Res<ReussirRcType, "pointer to the payload box">:$closureBoxRc);
  let assemblyFormat = [{
    `(` $token `:` qualified(type($token)) `)` `:` qualified(type($closureBoxRc)) attr-dict
  }];
  let hasVerifier = 1;
}

def ReussirClosureTransferOp : ReussirClosureOp<"transfer", []> {
  let summary = "Transfer bytes between closure boxes";
  let description = [{
    `reussir.closure.transfer` copy bytes between two closure boxes.
  }];
  let arguments = (ins Arg<ReussirClosureBoxRefType, "source reference",
      [MemRead]>:$src,
      Arg<ReussirClosureBoxRefType, "destination reference",
          [MemWrite]>:$dst);
  let assemblyFormat = [{
    $src `to` $dst `:` type($src) `to` type($dst) attr-dict
  }];
}

//===----------------------------------------------------------------------===//
// Reussir Poly FFI Operations
//===----------------------------------------------------------------------===//

def ReussirPolyFFIOp : ReussirOp<"polyffi", [
    DeclareOpInterfaceMethods<SymbolUserOpInterface>]> {
  let summary = "Polymorphic FFI instantiation";
  let description = [{
    `reussir.polyffi` instantiates the FFI format of the type.

    The operation takes a module texture string and a dictionary of parameters.
    The dictionary entries can specify types to be instantiated.

    For example, a dictionary entry can be "[:type:]" : SomeTypeAttr,
    meaning that instantiate the FFI format of the type.
  }];

  let arguments = (ins OptionalAttr<StrAttr>:$moduleTexture,
      OptionalAttr<ElementsAttr>:$compiledModule,
      OptionalAttr<DictionaryAttr>:$substitutions);

  let assemblyFormat = [{
    oilist (
      `texture` `(` $moduleTexture `)`
    | `compiled` `(` custom<CompiledModule>($compiledModule) `)`
    | `substitutions` `(` $substitutions `)`
    ) attr-dict
  }];

  let hasVerifier = 1;
}

//===----------------------------------------------------------------------===//
// Reussir Str Operations
//===----------------------------------------------------------------------===//

class ReussirStrOp<string mnemonic, list<Trait> traits>
    : ReussirOp<"str."#mnemonic, traits>;

def ReussirStrGlobalOp : ReussirStrOp<"global", [Symbol]> {
  let summary = "Create a global string literal";
  let description = [{
    `reussir.str.global` operation create a string literal in global storage.
  }];
  let arguments = (ins SymbolNameAttr:$sym_name, StrAttr:$payload);
  let assemblyFormat = [{
    $sym_name `=` $payload attr-dict
  }];
}

def ReussirStrLiteralOp
    : ReussirStrOp<
          "literal", [Pure, DeclareOpInterfaceMethods<SymbolUserOpInterface>]> {
  let summary = "Create a global string literal";
  let description = [{
    `reussir.str.literal` creates a reference to a global string literal.
  }];
  let arguments = (ins FlatSymbolRefAttr:$sym_name);
  let results = (outs Res<ReussirStrType, "literal type">:$literal);
  let assemblyFormat = [{
    $sym_name `:` type($literal) attr-dict
  }];
  let hasVerifier = 1;
}

def ReussirStrLenOp : ReussirStrOp<"len", [Pure]> {
  let summary = "Get the length of the string";
  let description = [{
    `reussir.str.len` returns the length of the string.
  }];
  let arguments = (ins Arg<ReussirStrType, "String to get length from">:$str);
  let results = (outs Res<Index, "Length of the string">:$len);
  let assemblyFormat = [{
    `(` $str `:` type($str) `)` `:` type($len) attr-dict
  }];
}

def ReussirStrDataPtrOp : ReussirStrOp<"data_ptr", [Pure]> {
  let summary = "Get the pointer to the bytes of the string";
  let description = [{
    `reussir.str.data_ptr` returns an opaque pointer to the first byte of the
    string.

    Example:

    ```mlir
    %p = reussir.str.data_ptr (%s : !reussir.str<global>) : !ptr.ptr<#ptr.generic_space>
    ```
  }];
  let arguments = (ins Arg<ReussirStrType, "String to point into">:$str);
  let results = (outs Res<Ptr_PtrType, "Pointer to the first byte">:$ptr);
  let assemblyFormat = [{
    `(` $str `:` type($str) `)` `:` qualified(type($ptr)) attr-dict
  }];
}

// Strings are immutable views of static storage, so inspecting their contents
// has no memory effects. Unchecked operations additionally require bounds
// proofs before they can be speculated.
def ReussirStrByteAtOp : ReussirStrOp<"byte_at", [Pure]> {
  let summary = "Get the character at a specific index";
  let description = [{
    `reussir.str.byte_at` returns the character at a byte offset. Return 0 if the index is out of bounds.
  }];
  let arguments = (ins Arg<ReussirStrType, "String to get character from">:$str,
      Arg<Index, "Index of character to get">:$index);
  let results = (outs Res<I8, "Character at index">:$charVal);
  let assemblyFormat = [{
    `(` $str `:` type($str) `)`
    `[` $index `:` type($index) `]`
    `:` type($charVal) attr-dict
  }];
}

def ReussirStrUnsafeByteAtOp
    : ReussirStrOp<"unsafe_byte_at", [NoMemoryEffect,
                                      DeclareOpInterfaceMethods<
                                          ConditionallySpeculatable>]> {
  let summary = "Get the character at a specific index without bounds check";
  let description = [{
    `reussir.str.unsafe_byte_at` returns the character at a byte offset.
    Undefined behavior if the index is out of bounds.
  }];
  let arguments = (ins Arg<ReussirStrType, "String to get character from">:$str,
      Arg<Index, "Index of character to get">:$index);
  let results = (outs Res<I8, "Character at index">:$charVal);
  let assemblyFormat = [{
    `(` $str `:` type($str) `)` 
    `[` $index `:` type($index) `]` 
    `:` type($charVal) attr-dict
  }];
}

def ReussirStrCastOp : ReussirStrOp<"cast", [Pure]> {
  let summary = "Cast a global string literal to a local string literal";
  let description = [{
    `reussir.str.cast` casts a global string literal to a local string literal.
   }];
  let arguments = (ins Arg<ReussirStrType, "Global string literal">:$globalStr);
  let results = (outs Res<ReussirStrType, "Local string literal">:$localStr);
  let assemblyFormat = [{
    `(` $globalStr `:` type($globalStr) `)` `:` type($localStr) attr-dict
   }];
  let hasVerifier = 1;
}

def ReussirStrSelectOp : ReussirStrOp<"select", [Pure]> {
  let summary = "Select the first matched pattern of the string";
  let description = [{
    `reussir.str.select` selects the first matched pattern of the string.
  }];
  let arguments = (ins Arg<ReussirStrType, "String to select">:$str,
      Arg<ArrayAttr, "Patterns to match">:$patterns);
  let results = (outs Res<Index, "Selected pattern">:$selected,
      Res<I1, "Matched found">:$found);
  let assemblyFormat = [{
    `(` $str `)` $patterns `:` functional-type(operands, results) attr-dict
  }];
}

def ReussirStrStartWithOp : ReussirStrOp<"startswith", [Pure]> {
  let summary = "Check if the string starts with a prefix";
  let description = [{
    `reussir.str.startswith` checks if the string starts with a prefix.
   }];
  let arguments = (ins Arg<ReussirStrType, "String to check">:$str,
      Arg<StrAttr, "Prefix to check">:$prefix);
  let results =
      (outs Res<I1, "Whether the string starts with the prefix">:$startsWith);
  let assemblyFormat = [{
    `(` $str `:` type($str) `)` 
    $prefix 
    `:` type($startsWith) attr-dict
   }];
}

def ReussirStrUnsafeStartWithOp
    : ReussirStrOp<"unsafe_startswith", [NoMemoryEffect,
                                         DeclareOpInterfaceMethods<
                                             ConditionallySpeculatable>]> {
  let summary = "Check if the string starts with a prefix without bounds check";
  let description = [{
    `reussir.str.unsafe_startswith` checks if the string starts with a prefix.
    Undefined behavior if the prefix is longer than the string.
   }];
  let arguments = (ins Arg<ReussirStrType, "String to check">:$str,
      Arg<StrAttr, "Prefix to check">:$prefix);
  let results =
      (outs Res<I1, "Whether the string starts with the prefix">:$startsWith);
  let assemblyFormat = [{
    `(` $str `:` type($str) `)` 
    $prefix 
    `:` type($startsWith) attr-dict
   }];
}

def ReussirStrSliceOp : ReussirStrOp<"slice", [Pure]> {
  let summary = "Slice the string from a byte offset";
  let description = [{
    `reussir.str.slice` returns a substring starting from the given offset.
    If offset is greater than length, returns an empty string.
  }];
  let arguments = (ins Arg<ReussirStrType, "String to slice">:$str,
      Arg<Index, "Byte offset">:$offset);
  let results = (outs Res<ReussirStrType, "Sliced string">:$result);
  let assemblyFormat = [{
    `(` $str `:` type($str) `)` `[` $offset `]` `:` type($result) attr-dict
  }];
}

def ReussirStrRefEqOp : ReussirStrOp<"ref_eq", [Pure]> {
  let summary = "Identity of two string views";
  let description = [{
    `reussir.str.ref_eq` compares two strings as *views*: true iff both the
    storage pointer and the length coincide. A straight-line residue for the
    fast paths of the content comparisons — identical views are equal
    without a byte scan; the converse implies nothing.
  }];
  let arguments = (ins Arg<ReussirStrType, "Left string">:$lhs,
      Arg<ReussirStrType, "Right string">:$rhs);
  let results = (outs Res<I1, "Whether the views are identical">:$same);
  let assemblyFormat = [{
    `(` $lhs `:` type($lhs) `,` $rhs `:` type($rhs) `)`
    `:` type($same) attr-dict
  }];
}

def ReussirStrUnsafeMemcmpOp
    : ReussirStrOp<"unsafe_memcmp", [NoMemoryEffect,
                                     DeclareOpInterfaceMethods<
                                         ConditionallySpeculatable>]> {
  let summary = "Byte comparison of two strings' leading bytes";
  let description = [{
    `reussir.str.unsafe_memcmp` compares the first `len` bytes of two
    strings with `memcmp` semantics: negative, zero, or positive. The
    straight-line byte-scan residue behind the content comparisons — the
    scf-level expansion supplies the guards. Undefined behavior when `len`
    exceeds either string's length.
  }];
  let arguments = (ins Arg<ReussirStrType, "Left string">:$lhs,
      Arg<ReussirStrType, "Right string">:$rhs,
      Arg<Index, "Number of leading bytes to compare">:$len);
  let results = (outs Res<I32, "Negative, zero, or positive ordering">:$order);
  let assemblyFormat = [{
    `(` $lhs `:` type($lhs) `,` $rhs `:` type($rhs) `)`
    `[` $len `]` `:` type($order) attr-dict
  }];
}

def ReussirStrEqualOp : ReussirStrOp<"equal", [Pure]> {
  let summary = "Byte equality of two strings";
  let description = [{
    `reussir.str.equal` compares two strings byte-wise: true iff the lengths
    match and every byte matches. Unlike `str.startswith`, both sides are
    runtime values rather than attribute patterns.
  }];
  let arguments = (ins Arg<ReussirStrType, "Left string">:$lhs,
      Arg<ReussirStrType, "Right string">:$rhs);
  let results = (outs Res<I1, "Whether the strings are equal">:$equal);
  let assemblyFormat = [{
    `(` $lhs `:` type($lhs) `,` $rhs `:` type($rhs) `)`
    `:` type($equal) attr-dict
  }];
}

def ReussirStrCompareOp : ReussirStrOp<"compare", [Pure]> {
  let summary = "Lexicographic three-way comparison of two strings";
  let description = [{
    `reussir.str.compare` compares two strings lexicographically by bytes,
    with length as the tiebreak for a shared prefix. The result follows the
    `memcmp` convention: negative for less, zero for equal, positive for
    greater — consumers compare it against zero rather than relying on
    exact -1/1 values.
  }];
  let arguments = (ins Arg<ReussirStrType, "Left string">:$lhs,
      Arg<ReussirStrType, "Right string">:$rhs);
  let results = (outs Res<I32, "Negative, zero, or positive ordering">:$order);
  let assemblyFormat = [{
    `(` $lhs `:` type($lhs) `,` $rhs `:` type($rhs) `)`
    `:` type($order) attr-dict
  }];
}

//===----------------------------------------------------------------------===//
// Reussir ConstSeq Operations
//===----------------------------------------------------------------------===//
// Constant sequences follow the str scheme: a global holds the data, and a
// literal is a `{ptr, len}` view of it.

class ReussirConstSeqOp<string mnemonic, list<Trait> traits>
    : ReussirOp<"const_seq."#mnemonic, traits>;

def ReussirConstSeqGlobalOp
    : ReussirConstSeqOp<"global", [Symbol, DeclareOpInterfaceMethods<
                                               SymbolUserOpInterface>]> {
  let summary = "Create a global constant sequence";
  let description = [{
    `reussir.const_seq.global` creates an immutable static array holding the
    elements of `payload`. A sequence of integer or floating-point scalars
    is a rank-1 dense attribute, which also determines the sequence type:

    ```mlir
    reussir.const_seq.global @ints = dense<[1, 2]> : tensor<2xi64>
    ```

    A sequence of aggregates names its type and lists its elements in an
    array attribute. Each element follows the element type: a scalar is a
    typed integer or float attribute; a nested sequence is the symbol of the
    `reussir.const_seq.global` holding its elements, whose element type must
    match; a compound value record is an array of its member values in
    member order; a variant value record is a two-element array of its tag
    and the arm's compound value.

    ```mlir
    reussir.const_seq.global @rows : !reussir.const_seq<!reussir.const_seq<i64>> = [@ints, @ints]
    reussir.const_seq.global @tiles : !reussir.const_seq<!tile> = [[@ints, true], [@ints, false]]
    reussir.const_seq.global @layouts : !reussir.const_seq<!layout> = [[0, []], [1, [[@ints, true]]]]
    ```
  }];
  let arguments = (ins SymbolNameAttr:$sym_name,
      OptionalAttr<TypeAttrOf<ReussirConstSeqType>>:$seq_type,
      AnyAttr:$payload);
  let assemblyFormat = [{
    $sym_name (`:` $seq_type^)? `=` $payload attr-dict
  }];
  let hasVerifier = 1;
  let extraClassDeclaration = [{
    /// The sequence type: `seq_type` when given, else the dense payload's.
    ::reussir::ConstSeqType getSequenceType();
    mlir::Type getElementType() { return getSequenceType().getElementType(); }
    /// The number of elements.
    uint64_t getLength();
  }];
}

def ReussirConstSeqLiteralOp
    : ReussirConstSeqOp<"literal", [Pure, DeclareOpInterfaceMethods<
                                              SymbolUserOpInterface>]> {
  let summary = "Reference a global constant sequence";
  let description = [{
    `reussir.const_seq.literal` creates a view of a
    `reussir.const_seq.global` with the same element type.
  }];
  let arguments = (ins FlatSymbolRefAttr:$sym_name);
  let results = (outs Res<ReussirConstSeqType, "Sequence view">:$seq);
  let assemblyFormat = [{
    $sym_name `:` type($seq) attr-dict
  }];
}

def ReussirConstSeqLenOp : ReussirConstSeqOp<"len", [Pure]> {
  let summary = "Get the length of a constant sequence";
  let arguments = (ins Arg<ReussirConstSeqType, "Sequence">:$seq);
  let results = (outs Res<Index, "Number of elements">:$len);
  let assemblyFormat = [{
    `(` $seq `:` type($seq) `)` `:` type($len) attr-dict
  }];
}

def ReussirConstSeqGetOp
    : ReussirConstSeqOp<"get",
                        [DeclareOpInterfaceMethods<MemoryEffectsOpInterface>,
                         DeclareOpInterfaceMethods<ConditionallySpeculatable>,
                         TypesMatchWith<"result type matches the element type",
                                        "seq", "value",
                                        "::llvm::cast<ConstSeqType>($_self)"
                                        ".getElementType()">]> {
  let summary = "Read an element of a constant sequence";
  let description = [{
    `reussir.const_seq.get` reads the element at `index`, panicking when the
    index is out of bounds. Convert-to-std expands the check into an `scf.if`
    whose successful branch is the same read marked `unsafe`.

    With `unsafe`, the read is not checked and an out-of-bounds index is
    undefined behavior. Speculation and effect-free elimination require a
    statically proven in-bounds index of a literal sequence.
  }];
  let arguments = (ins Arg<ReussirConstSeqType, "Sequence">:$seq,
      Arg<Index, "Element index">:$index, UnitAttr:$unsafe);
  let results = (outs Res<AnyType, "Element">:$value);
  let assemblyFormat = [{
    (`unsafe` $unsafe^)? `(` $seq `:` type($seq) `)` `[` $index `]`
    `:` type($value) attr-dict
  }];
}

def ReussirTrampolineOp
    : ReussirOp<"trampoline", [Symbol, DeclareOpInterfaceMethods<
                                           SymbolUserOpInterface>]> {
  let summary = "Trampoline for FFI calls";
  let description = [{
    `reussir.trampoline` describes an FFI boundary shim. In both directions
    `target` names the function with the *native* (Reussir-internal)
    signature and `sym_name` names the C-facing boundary symbol; the
    `direction` attribute picks which side the lowering materializes:

    - `export`: `target` is an existing internal definition; the lowering
      creates `sym_name` with the boundary signature, unpacking the boundary
      arguments and calling `target`.
    - `import`: `target` is an existing body-less declaration (callers call
      it natively); the lowering materializes `target`'s definition, packing
      the native arguments and calling the external boundary symbol
      `sym_name`, which it declares.

    The backend classifies a trampoline as trivial when it accepts fewer than
    four integral or pointer arguments and returns at most one integral or
    pointer result. Trivial trampolines forward directly with best-effort
    minimal overhead.

    Nontrivial trampolines use a backend-defined explicit boundary:

    - nontrivial returns use a leading return pointer parameter;
    - nontrivial argument lists are packed into a literal LLVM struct passed by
      pointer in source order.

    The boundary is deliberately platform-independent: only pointers and
    integers cross it, so no target-specific aggregate classification (and no
    `sret`/`byval`) is involved on either side.

    Currently only the `"C"` ABI is supported.
  }];
  let arguments = (ins DefaultValuedAttr<
                       TrampolineDirection,
                       "::reussir::TrampolineDirection::Export">:$direction,
      Arg<FlatSymbolRefAttr, "Wrapped target function">:$target,
      Arg<StrAttr, "ABI Name">:$abi_name,
      Arg<SymbolNameAttr, "Trampoline symbol name">:$sym_name);
  let assemblyFormat = [{
    $direction $abi_name $sym_name `=` $target attr-dict
  }];
}

//===----------------------------------------------------------------------===//
// Reussir Opaque Pointer Operations
//===----------------------------------------------------------------------===//
// Opaque pointers are `!ptr.ptr` values and use the upstream `ptr` dialect for
// arithmetic and memory access. The operations here cover the address
// manipulations that dialect does not provide.

class ReussirPtrOp<string mnemonic, list<Trait> traits>
    : ReussirOp<"ptr."#mnemonic, traits>;

def ReussirPtrAddrOp : ReussirPtrOp<"addr", [Pure]> {
  let summary = "The address of an opaque pointer";
  let description = [{
    `reussir.ptr.addr` returns the address of `ptr` as an integer. The address
    has the index width of the pointer's memory space and is zero-extended or
    truncated to the result type. The pointer's provenance is not exposed.

    Example:

    ```mlir
    %addr = reussir.ptr.addr %p : !ptr.ptr<#ptr.generic_space> -> i64
    ```
  }];
  let arguments = (ins Arg<Ptr_PtrType, "pointer">:$ptr);
  let results = (outs Res<AnySignlessIntegerOrIndex, "address">:$addr);
  let assemblyFormat = [{
    $ptr `:` qualified(type($ptr)) `->` type($addr) attr-dict
  }];
}

def ReussirPtrExposeAddrOp : ReussirPtrOp<"expose_addr", [Pure]> {
  let summary = "The address of an opaque pointer, exposing its provenance";
  let description = [{
    `reussir.ptr.expose_addr` returns the address of `ptr` as an integer, as
    `reussir.ptr.addr` does, and exposes the pointer's provenance as an LLVM
    `ptrtoint` does: a pointer later made from the address by
    `reussir.ptr.from_addr` may access the object `ptr` points into.

    Example:

    ```mlir
    %addr = reussir.ptr.expose_addr %p : !ptr.ptr<#ptr.generic_space> -> i64
    ```
  }];
  let arguments = (ins Arg<Ptr_PtrType, "pointer">:$ptr);
  let results = (outs Res<AnySignlessIntegerOrIndex, "address">:$addr);
  let assemblyFormat = [{
    $ptr `:` qualified(type($ptr)) `->` type($addr) attr-dict
  }];
}

def ReussirPtrFromAddrOp : ReussirPtrOp<"from_addr", [Pure]> {
  let summary = "An opaque pointer to an address";
  let description = [{
    `reussir.ptr.from_addr` converts an integer address to a pointer, as an
    LLVM `inttoptr` does: the pointer may access only objects whose provenance
    was exposed. The address is zero-extended or truncated to the index width
    of the pointer's memory space.

    Example:

    ```mlir
    %p = reussir.ptr.from_addr %addr : i64 -> !ptr.ptr<#ptr.generic_space>
    ```
  }];
  let arguments = (ins Arg<AnySignlessIntegerOrIndex, "address">:$addr);
  let results = (outs Res<Ptr_PtrType, "pointer">:$ptr);
  let assemblyFormat = [{
    $addr `:` type($addr) `->` qualified(type($ptr)) attr-dict
  }];
}

def ReussirPtrMaskOp
    : ReussirPtrOp<"mask", [Pure, AllTypesMatch<["ptr", "result"]>]> {
  let summary = "Mask the address bits of an opaque pointer";
  let description = [{
    `reussir.ptr.mask` clears the address bits of `ptr` that are zero in
    `mask` and keeps the pointer's provenance, as `llvm.ptrmask` does. The
    mask is zero-extended or truncated to the index width of the pointer's
    memory space.

    Example:

    ```mlir
    %q = reussir.ptr.mask %p, %mask : !ptr.ptr<#ptr.generic_space>, i64
    ```
  }];
  let arguments = (ins Arg<Ptr_PtrType, "pointer">:$ptr,
      Arg<AnySignlessIntegerOrIndex, "mask">:$mask);
  let results = (outs Res<Ptr_PtrType, "masked pointer">:$result);
  let assemblyFormat = [{
    $ptr `,` $mask `:` qualified(type($ptr)) `,` type($mask) attr-dict
  }];
}

def ReussirPtrExpandLoadOp
    : ReussirPtrOp<"expand_load", [AllTypesMatch<["passthrough", "result"]>]> {
  let summary = "Load consecutive elements into the set lanes of a vector";
  let description = [{
    `reussir.ptr.expand_load` reads as many consecutive elements from `ptr`
    as `mask` has set lanes and places them, in order, in those lanes, as
    `llvm.masked.expandload` does. The other lanes are those of
    `passthrough`.

    Example:

    ```mlir
    %v = reussir.ptr.expand_load %p, %mask, %pass : !ptr.ptr<#ptr.generic_space>, vector<8xi1>, vector<8xi32>
    ```
  }];
  let arguments = (ins Arg<Ptr_PtrType, "pointer", [MemRead]>:$ptr,
      Arg<VectorOfNonZeroRankOf<[I1]>, "mask">:$mask,
      Arg<AnyVectorOfNonZeroRank, "pass-through">:$passthrough);
  let results = (outs Res<AnyVectorOfNonZeroRank, "loaded vector">:$result);
  let assemblyFormat = [{
    $ptr `,` $mask `,` $passthrough `:` qualified(type($ptr)) `,` type($mask)
    `,` type($passthrough) attr-dict
  }];
}

def ReussirPtrCompressStoreOp : ReussirPtrOp<"compress_store", []> {
  let summary = "Store the set lanes of a vector consecutively";
  let description = [{
    `reussir.ptr.compress_store` writes the lanes of `value` whose `mask` bit
    is set to consecutive elements at `ptr`, in order, as
    `llvm.masked.compressstore` does.

    Example:

    ```mlir
    reussir.ptr.compress_store %v, %p, %mask : vector<8xi32>, !ptr.ptr<#ptr.generic_space>, vector<8xi1>
    ```
  }];
  let arguments = (ins Arg<AnyVectorOfNonZeroRank, "vector">:$value,
      Arg<Ptr_PtrType, "pointer", [MemWrite]>:$ptr,
      Arg<VectorOfNonZeroRankOf<[I1]>, "mask">:$mask);
  let assemblyFormat = [{
    $value `,` $ptr `,` $mask `:` type($value) `,` qualified(type($ptr)) `,`
    type($mask) attr-dict
  }];
}

def ReussirPtrLaunderInvariantGroupOp
    : ReussirPtrOp<"launder_invariant_group",
                   [AllTypesMatch<["ptr", "result"]>]> {
  let summary = "Start a new invariant group at an opaque pointer";
  let description = [{
    `reussir.ptr.launder_invariant_group` returns a pointer to the same
    address as `ptr` that belongs to a new invariant group, as
    `llvm.launder.invariant.group` does. Accesses marked `invariant_group`
    through the result are unrelated to those through `ptr`.

    Example:

    ```mlir
    %q = reussir.ptr.launder_invariant_group %p : !ptr.ptr<#ptr.generic_space>
    ```
  }];
  let arguments = (ins Arg<Ptr_PtrType, "pointer">:$ptr);
  let results = (outs Res<Ptr_PtrType, "laundered pointer">:$result);
  let assemblyFormat = "$ptr `:` qualified(type($ptr)) attr-dict";
}

def ReussirPtrStripInvariantGroupOp
    : ReussirPtrOp<"strip_invariant_group",
                   [Pure, AllTypesMatch<["ptr", "result"]>]> {
  let summary = "Remove the invariant group of an opaque pointer";
  let description = [{
    `reussir.ptr.strip_invariant_group` returns a pointer to the same address
    as `ptr` that belongs to no invariant group, as
    `llvm.strip.invariant.group` does.

    Example:

    ```mlir
    %q = reussir.ptr.strip_invariant_group %p : !ptr.ptr<#ptr.generic_space>
    ```
  }];
  let arguments = (ins Arg<Ptr_PtrType, "pointer">:$ptr);
  let results = (outs Res<Ptr_PtrType, "stripped pointer">:$result);
  let assemblyFormat = "$ptr `:` qualified(type($ptr)) attr-dict";
}

//===----------------------------------------------------------------------===//
// Reussir Vector Operations
//===----------------------------------------------------------------------===//
// Vectors are builtin `vector` values and use the upstream `vector` dialect.
// The operations here cover what that dialect does not provide.

class ReussirVectorOp<string mnemonic, list<Trait> traits>
    : ReussirOp<"vector."#mnemonic, traits>;

def ReussirVectorCttzEltsOp : ReussirVectorOp<"cttz_elts", [Pure]> {
  let summary = "Count the trailing zero elements of a mask";
  let description = [{
    `reussir.vector.cttz_elts` counts the lanes of `mask` before its first set
    lane, as `llvm.experimental.cttz.elts` does. The result is the number of
    lanes when no lane is set, and its type must be wide enough to hold that
    number. The mask may be scalable.

    Example:

    ```mlir
    %n = reussir.vector.cttz_elts %mask : vector<[16]xi1> -> i64
    ```
  }];
  let arguments = (ins Arg<VectorOfRankAndType<[1], [I1]>, "mask">:$mask);
  let results = (outs
      Res<AnySignlessInteger, "lanes before the first set lane">:$result);
  let assemblyFormat = "$mask `:` type($mask) `->` type($result) attr-dict";
}

def ReussirVectorSwizzleLanesOp : ReussirVectorOp<"swizzle_lanes", [Pure]> {
  let summary = "The widest vector of bytes the target shuffles by an index";
  let description = [{
    `reussir.vector.swizzle_lanes` is the number of lanes of the widest vector
    of bytes that the target shuffles by a computed index with one
    instruction, and zero on a target without such an instruction. It is a
    constant of the target, which the module does not name, so
    `reussir-lowering-basic-ops` replaces the operation with the number it is
    given as `swizzle-lanes`.

    Example:

    ```mlir
    %lanes = reussir.vector.swizzle_lanes : i64
    ```
  }];
  let results = (outs Res<AnySignlessInteger, "number of lanes">:$result);
  let assemblyFormat = "attr-dict `:` type($result)";
}
#endif // REUSSIR_IR_REUSSIROPS_TD
