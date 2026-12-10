// RUN: %reussir-opt %s --pass-pipeline='builtin.module(reussir-closure-outlining,convert-scf-to-cf,reussir-lowering-basic-ops{closure-wpd=1})' | %FileCheck %s

// Plain and atomic closures with the same return type cannot alias, so their
// WPD family ids stay disjoint.

module @test attributes { dlti.dl_spec = #dlti.dl_spec<#dlti.dl_entry<i64, dense<64> : vector<2xi64>>>} {
  func.func @make_plain() -> !reussir.rc<!reussir.closure<(i32) -> i32>> {
    %token = reussir.token.alloc : !reussir.token<align: 8, size: 32>
    %closure = reussir.closure.create -> !reussir.rc<!reussir.closure<(i32) -> i32>> {
      token(%token : !reussir.token<align: 8, size: 32>)
      body {
        ^bb0(%a : i32):
          reussir.closure.yield %a : i32
      }
    }
    return %closure : !reussir.rc<!reussir.closure<(i32) -> i32>>
  }

  func.func @make_atomic() -> !reussir.rc<!reussir.closure<(i32) -> i32> atomic> {
    %token = reussir.token.alloc : !reussir.token<align: 8, size: 32>
    %closure = reussir.closure.create -> !reussir.rc<!reussir.closure<(i32) -> i32> atomic> {
      token(%token : !reussir.token<align: 8, size: 32>)
      body {
        ^bb0(%a : i32):
          reussir.closure.yield %a : i32
      }
    }
    return %closure : !reussir.rc<!reussir.closure<(i32) -> i32> atomic>
  }
}

// CHECK: reussir.closure.vtable
// CHECK-SAME: reussir.wpd.type_id = "reussir.closure.wpd.[[ID:[0-9A-Za-z]+]]"
// CHECK: reussir.closure.vtable
// CHECK-SAME: reussir.wpd.type_id = "reussir.closure.wpd.atomic.[[ID]]"
