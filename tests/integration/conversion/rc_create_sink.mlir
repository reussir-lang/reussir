// RUN: %reussir-opt %s --split-input-file --reussir-rc-create-sink | %FileCheck %s

// The reuse branch takes the storage of a plain box, whose count stays at 1.
module attributes { dlti.dl_spec = #dlti.dl_spec<#dlti.dl_entry<i64, dense<64> : vector<2xi64>>> } {
  func.func @sink(%cond: i1, %old: !reussir.rc<i64>,
                  %value: i64) -> !reussir.rc<i64> {
    %token = "scf.if"(%cond) ({
      %reused = reussir.rc.reinterpret(%old : !reussir.rc<i64>) : !reussir.token<align: 8, size: 16>
      %laundered = reussir.token.launder(%reused : !reussir.token<align: 8, size: 16>) : !reussir.token<align: 8, size: 16>
      scf.yield %laundered : !reussir.token<align: 8, size: 16>
    }, {
      %fresh = reussir.token.alloc : !reussir.token<align: 8, size: 16>
      scf.yield %fresh : !reussir.token<align: 8, size: 16>
    }) {reussir.expanded_ensure} : (i1) -> !reussir.token<align: 8, size: 16>
    %rc = reussir.rc.create value(%value : i64) token(%token : !reussir.token<align: 8, size: 16>) : !reussir.rc<i64>
    return %rc : !reussir.rc<i64>
  }
}

// CHECK-LABEL: func.func @sink
// CHECK: %[[RC:.*]] = scf.if %{{.*}} -> (!reussir.rc<i64>) {
// CHECK: reussir.rc.create value(%{{.*}} : i64) token(%{{.*}} : !reussir.token<{{.*}}>) skip_rc : !reussir.rc<i64>
// CHECK: scf.yield %{{.*}} : !reussir.rc<i64>
// CHECK: } else {
// CHECK: reussir.rc.create value(%{{.*}} : i64) token(%{{.*}} : !reussir.token<{{.*}}>) : !reussir.rc<i64>
// CHECK: scf.yield %{{.*}} : !reussir.rc<i64>
// CHECK: return %[[RC]] : !reussir.rc<i64>

// -----

// The unique path of an atomic decrement (`rc.fetch_sub`) sets the count to
// 0. A create that reuses that storage must store its count.
module attributes { dlti.dl_spec = #dlti.dl_spec<#dlti.dl_entry<i64, dense<64> : vector<2xi64>>> } {
  func.func @atomic_source(%cond: i1, %old: !reussir.rc<i64 atomic>,
                           %value: i64) -> !reussir.rc<i64 atomic> {
    %token = "scf.if"(%cond) ({
      %reused = reussir.rc.reinterpret(%old : !reussir.rc<i64 atomic>) : !reussir.token<align: 8, size: 16>
      %laundered = reussir.token.launder(%reused : !reussir.token<align: 8, size: 16>) : !reussir.token<align: 8, size: 16>
      scf.yield %laundered : !reussir.token<align: 8, size: 16>
    }, {
      %fresh = reussir.token.alloc : !reussir.token<align: 8, size: 16>
      scf.yield %fresh : !reussir.token<align: 8, size: 16>
    }) {reussir.expanded_ensure} : (i1) -> !reussir.token<align: 8, size: 16>
    %rc = reussir.rc.create value(%value : i64) token(%token : !reussir.token<align: 8, size: 16>) : !reussir.rc<i64 atomic>
    return %rc : !reussir.rc<i64 atomic>
  }
}

// CHECK-LABEL: func.func @atomic_source
// CHECK: scf.if %{{.*}} -> (!reussir.rc<i64 atomic>) {
// CHECK-NOT: skip_rc
// CHECK: return

// -----

// A token of unknown origin can come from an atomic box. The create stores
// its count.
module attributes { dlti.dl_spec = #dlti.dl_spec<#dlti.dl_entry<i64, dense<64> : vector<2xi64>>> } {
  func.func @unknown_source(%cond: i1,
                            %existing: !reussir.token<align: 8, size: 16>,
                            %value: i64) -> !reussir.rc<i64> {
    %token = "scf.if"(%cond) ({
      scf.yield %existing : !reussir.token<align: 8, size: 16>
    }, {
      %fresh = reussir.token.alloc : !reussir.token<align: 8, size: 16>
      scf.yield %fresh : !reussir.token<align: 8, size: 16>
    }) {reussir.expanded_ensure} : (i1) -> !reussir.token<align: 8, size: 16>
    %rc = reussir.rc.create value(%value : i64) token(%token : !reussir.token<align: 8, size: 16>) : !reussir.rc<i64>
    return %rc : !reussir.rc<i64>
  }
}

// CHECK-LABEL: func.func @unknown_source
// CHECK: scf.if %{{.*}} -> (!reussir.rc<i64>) {
// CHECK-NOT: skip_rc
// CHECK: return
