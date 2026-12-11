// RUN: %reussir-opt %s | %reussir-opt | %FileCheck %s --check-prefix=ROUNDTRIP
// RUN: %reussir-opt %s --reussir-convert-to-std | %FileCheck %s --check-prefix=STD
// RUN: %reussir-opt %s --pass-pipeline='builtin.module(reussir-attach-native-target,func.func(reussir-token-instantiation),reussir-rc-decrement-expansion,reussir-acquire-drop-expansion,reussir-convert-to-std,reussir-acquire-drop-expansion{expand-decrement=1 outline-record=1},func.func(reussir-token-reuse),reussir-convert-to-std,convert-scf-to-cf,reussir-lowering-basic-ops,convert-to-llvm,reconcile-unrealized-casts,canonicalize,cse)' | %reussir-translate --mlir-to-llvmir | %FileCheck %s --check-prefix=LLVM

!flatlock_i64 = !reussir.rc<!reussir.cell<i64 flatlock> atomic>

// A flatlock access with a combine_limit operand gives that value to its
// sync.combining_lock.critical_section, which passes it to the slow-path call.
// An access without the operand passes -1, that is, no limit.
module {
  // ROUNDTRIP-LABEL: func.func @get_bounded
  // ROUNDTRIP: reussir.cell.get(%{{.*}} : !reussir.rc<!reussir.cell<i64 flatlock> atomic>) combine_limit(%arg1) : i64
  // STD-LABEL: func.func @get_bounded
  // STD: func.call @__sync_trampoline_mlir_sync_combining_lock_attach_slow_path(%{{.*}}, %{{.*}}, %arg1)
  // LLVM-LABEL: define i64 @get_bounded(ptr %0, i64 %1)
  // LLVM: call preserve_mostcc void @__sync_trampoline_mlir_sync_combining_lock_attach_slow_path(ptr %{{.*}}, ptr %{{.*}}, i64 %1)
  func.func @get_bounded(%cell: !flatlock_i64, %limit: i64) -> i64 {
    %value = reussir.cell.get(%cell : !flatlock_i64) combine_limit(%limit) : i64
    return %value : i64
  }

  // ROUNDTRIP-LABEL: func.func @set_bounded
  // ROUNDTRIP: reussir.cell.set(%{{.*}} : i64, %{{.*}} : !reussir.rc<!reussir.cell<i64 flatlock> atomic>) combine_limit(%arg1)
  // STD-LABEL: func.func @set_bounded
  // STD: func.call @__sync_trampoline_mlir_sync_combining_lock_attach_slow_path(%{{.*}}, %{{.*}}, %arg1)
  // LLVM-LABEL: define void @set_bounded(ptr %0, i64 %1, i64 %2)
  // LLVM: call preserve_mostcc void @__sync_trampoline_mlir_sync_combining_lock_attach_slow_path(ptr %{{.*}}, ptr %{{.*}}, i64 %1)
  func.func @set_bounded(%cell: !flatlock_i64, %limit: i64, %value: i64) {
    reussir.cell.set(%value : i64, %cell : !flatlock_i64) combine_limit(%limit)
    return
  }

  // ROUNDTRIP-LABEL: func.func @rmw_bounded
  // ROUNDTRIP: reussir.cell.rmw(%{{.*}} : !reussir.rc<!reussir.cell<i64 flatlock> atomic>) combine_limit(%arg1) {
  // STD-LABEL: func.func @rmw_bounded
  // STD: func.call @__sync_trampoline_mlir_sync_combining_lock_attach_slow_path(%{{.*}}, %{{.*}}, %arg1)
  // LLVM-LABEL: define void @rmw_bounded(ptr %0, i64 %1)
  // LLVM: call preserve_mostcc void @__sync_trampoline_mlir_sync_combining_lock_attach_slow_path(ptr %{{.*}}, ptr %{{.*}}, i64 %1)
  func.func @rmw_bounded(%cell: !flatlock_i64, %limit: i64) {
    reussir.cell.rmw(%cell : !flatlock_i64) combine_limit(%limit) {
      ^bb0(%current: i64):
        reussir.cell.yield(%current : i64)
    }
    return
  }

  // ROUNDTRIP-LABEL: func.func @rmw_unbounded
  // ROUNDTRIP: reussir.cell.rmw(%{{.*}} : !reussir.rc<!reussir.cell<i64 flatlock> atomic>) {
  // STD-LABEL: func.func @rmw_unbounded
  // STD: %[[NONE:.+]] = arith.constant -1 : i64
  // STD: func.call @__sync_trampoline_mlir_sync_combining_lock_attach_slow_path(%{{.*}}, %{{.*}}, %[[NONE]])
  // LLVM-LABEL: define void @rmw_unbounded(ptr %0)
  // LLVM: call preserve_mostcc void @__sync_trampoline_mlir_sync_combining_lock_attach_slow_path(ptr %{{.*}}, ptr %{{.*}}, i64 -1)
  func.func @rmw_unbounded(%cell: !flatlock_i64) {
    reussir.cell.rmw(%cell : !flatlock_i64) {
      ^bb0(%current: i64):
        reussir.cell.yield(%current : i64)
    }
    return
  }
}
