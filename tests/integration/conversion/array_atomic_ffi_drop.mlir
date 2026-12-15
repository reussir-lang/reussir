// RUN: %reussir-opt %s --verify-each \
// RUN:   --pass-pipeline='builtin.module(reussir-attach-native-target,func.func(reussir-token-instantiation),reussir-closure-outlining,reussir-lowering-region-patterns,func.func(reussir-inc-dec-cancellation),reussir-rc-decrement-expansion,func.func(reussir-infer-variant-tag),reussir-acquire-drop-expansion,reussir-convert-to-std,func.func(reussir-inc-dec-cancellation),reussir-acquire-drop-expansion{expand-decrement=1 outline-record=1},func.func(reussir-token-reuse),reussir-convert-to-std,func.func(reussir-rc-create-sink),func.func(reussir-rc-create-fusion),reussir-trmc-recursion-analysis,reussir-compile-polymorphic-ffi,canonicalize,cse,control-flow-sink,expand-strided-metadata,lower-affine,canonicalize,convert-scf-to-cf,reussir-lowering-basic-ops,convert-to-llvm,reconcile-unrealized-casts,cse,canonicalize)' \
// RUN:   -o %t.mlir
// RUN: %reussir-translate --mlir-to-llvmir %t.mlir | %opt -S -O2 -o %t.ll
// RUN: %llc %t.ll -relocation-model=pic -filetype=obj -o %t.o
// RUN: %cc %t.o %S/array_atomic_ffi_drop.c -o %t.exe -L%library_path -lreussir_rt %rpath_flag %extra_sys_libs
// RUN: %t.exe

// The drop of an array of atomic foreign object boxes gives each element to
// its cleanup function with no change of the count (#1204). The cleanup function
// decrements the count, and the last call frees the object. Each array holds
// the same handle four times, in a plain and in an atomic array box.

!handle = !reussir.rc<!reussir.ffi_object<"AtomicHandle", @atomic_cleanup> atomic>
!array = !reussir.rc<!reussir.array<4 x !handle>>
!atomic_array = !reussir.rc<!reussir.array<4 x !handle> atomic>

module {
  func.func private @atomic_cleanup(!handle)

  func.func @make(%handle: !handle) -> !array {
    %array = reussir.array.create extents() : !array body {
      ^bb0(%i: index):
        reussir.rc.inc(%handle : !handle)
        reussir.scf.yield %handle : !handle
    }
    reussir.rc.dec(%handle : !handle)
    return %array : !array
  }

  func.func @make_atomic(%handle: !handle) -> !atomic_array {
    %array = reussir.array.create extents() : !atomic_array body {
      ^bb0(%i: index):
        reussir.rc.inc(%handle : !handle)
        reussir.scf.yield %handle : !handle
    }
    reussir.rc.dec(%handle : !handle)
    return %array : !atomic_array
  }

  func.func @drop(%array: !array) {
    reussir.rc.dec(%array : !array)
    return
  }

  func.func @drop_atomic(%array: !atomic_array) {
    reussir.rc.dec(%array : !atomic_array)
    return
  }
}
