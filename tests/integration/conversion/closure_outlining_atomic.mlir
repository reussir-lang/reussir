// RUN: %reussir-opt %s -reussir-closure-outlining | %FileCheck %s --implicit-check-not=reussir.rc.set --implicit-check-not='reussir.rc.fetch('

// The vtable functions of an atomically counted closure box. Clone and drop
// run on each thread that holds the closure, so the functions take the box
// at its atomic kind, and each release is one `rc.fetch_sub`.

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
// CHECK: %[[EVAL_COUNT:.+]] = reussir.rc.fetch_sub(%arg0 :
// CHECK: arith.cmpi ugt, %[[EVAL_COUNT]],

// CHECK-LABEL: func.func private @{{.*}}5clone(
// CHECK-SAME: %arg0: !reussir.rc<!reussir.closure_box<{{.*}}> atomic>{{.*}}) -> (!reussir.rc<!reussir.closure_box<{{.*}}> atomic>
// CHECK: reussir.closure.instantiate{{.*}} atomic>

// CHECK-LABEL: func.func private @{{.*}}4drop(
// CHECK-SAME: !reussir.rc<!reussir.closure_box<{{.*}}> atomic>
// CHECK: %[[DROP_COUNT:.+]] = reussir.rc.fetch_sub(%arg0 :
// CHECK: arith.cmpi ugt, %[[DROP_COUNT]],
