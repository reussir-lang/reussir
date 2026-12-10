// RUN: %reussir-opt %s -reussir-closure-outlining | %FileCheck %s --implicit-check-not=reussir.rc.set --implicit-check-not='reussir.rc.fetch('
// RUN: %reussir-opt %s -reussir-closure-outlining --reussir-acquire-drop-expansion='outline-record=true expand-decrement=true drop-order=backward' | %FileCheck %s --check-prefix=WORKLIST

// The vtable functions of an atomically counted closure box. `evaluate` runs
// on a unique box and frees it right after loading the payload without
// `rc.fetch_sub`. `clone` acquires payload fields through `ref.acquire`.
// `drop` subtracts with `rc.fetch_sub` and skips the worklist bridge on
// non-final drops.

!elt = !reussir.rc<i64 atomic>
!closure = !reussir.rc<!reussir.closure<(!elt, i64) -> i64> atomic>

module @test attributes { dlti.dl_spec = #dlti.dl_spec<#dlti.dl_entry<i64, dense<64> : vector<2xi64>>, #dlti.dl_entry<i32, dense<32> : vector<2xi64>>>} {
  func.func @make() -> !closure {
    %token = reussir.token.alloc : !reussir.token<align: 8, size: 40>
    %closure = reussir.closure.create -> !closure {
      token(%token : !reussir.token<align: 8, size: 40>)
      body {
        ^bb0(%captured : !elt, %x : i64):
          reussir.rc.dec(%captured : !elt)
          reussir.closure.yield %x : i64
      }
    }
    return %closure : !closure
  }
}

// CHECK-LABEL: func.func private @{{.*}}8evaluate(
// CHECK-SAME: !reussir.rc<!reussir.closure_box<{{.*}}> unspecified atomic>
// CHECK-NOT: reussir.rc.fetch_sub
// CHECK: %[[EVAL_TOK:.+]] = reussir.rc.reinterpret(%arg0 :
// CHECK: reussir.token.free(%[[EVAL_TOK]]
// CHECK: reussir.rc.dec
// CHECK: return

// CHECK-LABEL: func.func private @{{.*}}5clone(
// CHECK-SAME: %arg0: !reussir.rc<!reussir.closure_box<{{.*}}> atomic>{{.*}}) -> (!reussir.rc<!reussir.closure_box<{{.*}}> atomic>
// CHECK: reussir.closure.instantiate{{.*}} atomic>
// CHECK: reussir.ref.acquire(%{{.+}} : !reussir.ref<!reussir.rc<i64 atomic> atomic>)

// CHECK-LABEL: func.func private @{{.*}}4drop(
// CHECK-SAME: !reussir.rc<!reussir.closure_box<{{.*}}> atomic>
// CHECK: %[[DROP_COUNT:.+]] = reussir.rc.fetch_sub(%arg0 :
// CHECK: %[[DROP_LAST:.+]] = arith.cmpi eq, %[[DROP_COUNT]],
// CHECK: scf.if %[[DROP_LAST]] {
// CHECK: reussir.ref.drop
// CHECK: reussir.token.free

// WORKLIST-LABEL: func.func private @{{.*}}4drop.worklist.backward(
// WORKLIST-NOT: reussir.rc.fetch_sub(%arg0
// WORKLIST: reussir.rc.borrow(%arg0 :
// WORKLIST: reussir.token.free

// WORKLIST-LABEL: func.func private @{{.*}}4drop(
// WORKLIST: %[[W_COUNT:.+]] = reussir.rc.fetch_sub(%arg0 :
// WORKLIST: %[[W_LAST:.+]] = arith.cmpi eq, %[[W_COUNT]],
// WORKLIST: scf.if %[[W_LAST]] {
// WORKLIST-NEXT: reussir.drop.join @{{.*}}4drop.worklist.backward(%arg0
