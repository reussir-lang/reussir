// RUN: %reussir-opt %s --reussir-instrument-coverage --mlir-print-local-scope | %FileCheck %s
// RUN: %reussir-opt %s --reussir-instrument-coverage --mlir-print-debuginfo \
// RUN:   | %reussir-opt --reussir-instrument-coverage --mlir-print-local-scope \
// RUN:   | %FileCheck %s

// CHECK-DAG: llvm.mlir.global private constant @__profn_choose("choose")
// CHECK-DAG: llvm.mlir.global private constant @__profn_choose_moved("choose_moved")
// CHECK-DAG: llvm.mlir.global private constant @__profn_count("count")
// CHECK-DAG: llvm.mlir.global private constant @__profn_a.rr_helper("a.rr:helper")

module attributes {reussir.coverage.include = []} {
  // CHECK-LABEL: func.func @choose(
  // CHECK-SAME: reussir.coverage.map = #reussir.coverage_map<name = "choose", hash = [[HASH:[0-9]+]], counters = 3,
  // CHECK-SAME: regions = [#reussir.coverage_region<code, 0, loc("a.rr":1:1 to 7:2)>, #reussir.coverage_region<code, 1, loc("a.rr":3:5 to :10)>, #reussir.coverage_region<code, 2, loc("a.rr":5:5 to :10)>,
  // CHECK-SAME: #reussir.coverage_region<gap, 1, loc("a.rr":2:4 to 3:5)>, #reussir.coverage_region<gap, 2, loc("a.rr":3:10 to 5:5)>, #reussir.coverage_region<gap, 2, loc("a.rr":5:10 to 6:4)>]>
  // CHECK: %[[NAME:.+]] = llvm.mlir.addressof @__profn_choose : !llvm.ptr
  // CHECK-NEXT: %[[FUNCTION_HASH:.+]] = llvm.mlir.constant([[HASH]] : i64) : i64
  // CHECK-NEXT: %[[COUNTERS:.+]] = llvm.mlir.constant(3 : i32) : i32
  // CHECK-NEXT: %[[INDEX:.+]] = llvm.mlir.constant(0 : i32) : i32
  // CHECK-NEXT: llvm.call_intrinsic "llvm.instrprof.increment"(%[[NAME]], %[[FUNCTION_HASH]], %[[COUNTERS]], %[[INDEX]]) : (!llvm.ptr, i64, i32, i32) -> ()
  // CHECK: scf.if
  // CHECK: llvm.mlir.constant([[HASH]] : i64)
  // CHECK: llvm.mlir.constant(1 : i32)
  // CHECK-NEXT: llvm.call_intrinsic "llvm.instrprof.increment"
  // CHECK-NEXT: arith.addi
  // CHECK: } else {
  // CHECK: llvm.mlir.constant(2 : i32)
  // CHECK-NEXT: llvm.call_intrinsic "llvm.instrprof.increment"
  // CHECK-NEXT: arith.muli
  func.func @choose(%c: i1, %x: i64) -> i64 {
    %r = scf.if %c -> (i64) {
      %a = arith.addi %x, %x : i64 loc("a.rr":3:5 to 3:10)
      scf.yield %a : i64 loc("a.rr":3:5 to 3:10)
    } else {
      %m = arith.muli %x, %x : i64 loc("a.rr":5:5 to 5:10)
      scf.yield %m : i64 loc("a.rr":5:5 to 5:10)
    } loc("a.rr":2:3 to 6:4)
    return %r : i64 loc("a.rr":2:3 to 6:4)
  } loc("a.rr":1:1 to 7:2)

  // Identical structure at a different file and line keeps the same hash.
  // CHECK-LABEL: func.func @choose_moved(
  // CHECK-SAME: reussir.coverage.map = #reussir.coverage_map<name = "choose_moved", hash = [[HASH]], counters = 3,
  // CHECK-SAME: regions = [#reussir.coverage_region<code, 0, loc("b.rr":101:1 to 107:2)>, #reussir.coverage_region<code, 1, loc("b.rr":103:5 to :10)>, #reussir.coverage_region<code, 2, loc("b.rr":105:5 to :10)>,
  // CHECK-SAME: #reussir.coverage_region<gap, 1, loc("b.rr":102:4 to 103:5)>, #reussir.coverage_region<gap, 2, loc("b.rr":103:10 to 105:5)>, #reussir.coverage_region<gap, 2, loc("b.rr":105:10 to 106:4)>]>
  func.func @choose_moved(%c: i1, %x: i64) -> i64 {
    %r = scf.if %c -> (i64) {
      %a = arith.addi %x, %x : i64 loc("b.rr":103:5 to 103:10)
      scf.yield %a : i64 loc("b.rr":103:5 to 103:10)
    } else {
      %m = arith.muli %x, %x : i64 loc("b.rr":105:5 to 105:10)
      scf.yield %m : i64 loc("b.rr":105:5 to 105:10)
    } loc("b.rr":102:3 to 106:4)
    return %r : i64 loc("b.rr":102:3 to 106:4)
  } loc("b.rr":101:1 to 107:2)

  // CHECK-LABEL: func.func @count(
  // CHECK-SAME: regions = [#reussir.coverage_region<code, 0, loc("a.rr":8:1 to 14:2)>, #reussir.coverage_region<code, 1, loc("a.rr":10:9 to :14)>, #reussir.coverage_region<code, 2, loc("a.rr":11:5 to :15)>,
  // CHECK-SAME: #reussir.coverage_region<gap, 1, loc("a.rr":10:4 to :9)>, #reussir.coverage_region<gap, 2, loc("a.rr":10:14 to 11:5)>, #reussir.coverage_region<gap, 2, loc("a.rr":11:15 to 12:4)>]>
  // CHECK: llvm.mlir.constant(0 : i32)
  // CHECK-NEXT: llvm.call_intrinsic "llvm.instrprof.increment"
  // CHECK: scf.while
  // CHECK: llvm.mlir.constant(1 : i32)
  // CHECK-NEXT: llvm.call_intrinsic "llvm.instrprof.increment"
  // CHECK-NEXT: arith.cmpi
  // CHECK: } do {
  // CHECK: llvm.mlir.constant(2 : i32)
  // CHECK-NEXT: llvm.call_intrinsic "llvm.instrprof.increment"
  func.func @count(%n: i64) -> i64 {
    %zero = arith.constant 0 : i64 loc("a.rr":9:13 to 9:14)
    %r = scf.while (%i = %zero) : (i64) -> i64 {
      %lt = arith.cmpi slt, %i, %n : i64 loc("a.rr":10:9 to 10:14)
      scf.condition(%lt) %i : i64 loc("a.rr":10:9 to 10:14)
    } do {
    ^bb0(%i: i64):
      %one = arith.constant 1 : i64 loc("a.rr":11:14 to 11:15)
      %next = arith.addi %i, %one : i64 loc("a.rr":11:5 to 11:15)
      scf.yield %next : i64 loc("a.rr":11:5 to 11:15)
    } loc("a.rr":10:3 to 12:4)
    return %r : i64 loc("a.rr":13:3 to 13:4)
  } loc("a.rr":8:1 to 14:2)

  // Local linkage puts the file name into the PGO name. A region with no
  // located op gets no counter.
  // CHECK-LABEL: func.func @helper(
  // CHECK-SAME: name = "a.rr:helper", hash = {{[0-9]+}}, counters = 1, regions = [#reussir.coverage_region<code, 0, loc("a.rr":15:1 to 18:2)>]>
  // CHECK: llvm.mlir.addressof @__profn_a.rr_helper
  // CHECK: scf.if
  // CHECK-NOT: llvm.instrprof.increment
  // CHECK: return
  func.func @helper(%c: i1, %x: i64) attributes {llvm.linkage = #llvm.linkage<internal>} {
    scf.if %c {
      %a = arith.addi %x, %x : i64 loc(unknown)
      scf.yield loc(unknown)
    } loc("a.rr":16:3 to 16:20)
    return loc("a.rr":17:3 to 17:9)
  } loc("a.rr":15:1 to 18:2)

  // CHECK-LABEL: func.func @unlocated(
  // CHECK-NOT: reussir.coverage.map
  // CHECK-NOT: llvm.instrprof.increment
  // CHECK: return
  func.func @unlocated(%x: i64) -> i64 {
    return %x : i64 loc(unknown)
  } loc(unknown)

  // CHECK-LABEL: func.func @excluded(
  // CHECK-NOT: reussir.coverage.map
  // CHECK-NOT: llvm.instrprof.increment
  // CHECK: return
  func.func @excluded(%x: i64) -> i64 attributes {reussir.coverage = false} {
    return %x : i64 loc("a.rr":20:3 to 20:9)
  } loc("a.rr":19:1 to 21:2)

  // An op with the location of the op that holds its region is a part of
  // that op: the `else` that the frontend makes for an `if` with no `else`,
  // and the regions that the lowering makes for one call.
  // CHECK-LABEL: func.func @ping(
  // CHECK-SAME: regions = [#reussir.coverage_region<code, 0, loc("r.rr":1:22 to 5:2)>, #reussir.coverage_region<code, 1, loc("r.rr":3:9 to :15)>,
  // CHECK-SAME: #reussir.coverage_region<gap, 1, loc("r.rr":2:6 to 3:9)>, #reussir.coverage_region<gap, 1, loc("r.rr":3:15 to 4:6)>]>
  func.func @ping(%c: i1) {
    scf.if %c {
      func.call @tick() : () -> () loc("r.rr":3:9 to 3:15)
      scf.yield loc("r.rr":3:9 to 3:15)
    } else {
      scf.yield loc("r.rr":2:5 to 4:6)
    } loc("r.rr":2:5 to 4:6)
    return loc("r.rr":1:22 to 5:2)
  } loc("r.rr":1:22 to 5:2)

  // CHECK-LABEL: func.func @fold(
  // CHECK-SAME: counters = 1, regions = [#reussir.coverage_region<code, 0, loc("s.rr":4:20 to 6:2)>]>
  func.func @fold(%p: i1, %n: index) {
    %flag = arith.xori %p, %p : i1 loc("s.rr":5:5 to 5:30)
    scf.if %flag {
      func.call @tick() : () -> () loc("s.rr":5:5 to 5:30)
      scf.yield loc("s.rr":5:5 to 5:30)
    } else {
      scf.yield loc("s.rr":5:5 to 5:30)
    } loc("s.rr":5:5 to 5:30)
    %c0 = arith.constant 0 : index loc("s.rr":5:5 to 5:30)
    %c1 = arith.constant 1 : index loc("s.rr":5:5 to 5:30)
    scf.for %i = %c0 to %n step %c1 {
      func.call @tick() : () -> () loc("s.rr":5:5 to 5:30)
      scf.yield loc("s.rr":5:5 to 5:30)
    } loc("s.rr":5:5 to 5:30)
    return loc("s.rr":4:20 to 6:2)
  } loc("s.rr":4:20 to 6:2)

  // The default region of a switch is the first region of the op, but it is
  // the last in the source. Each gap gets the counter of the region after it.
  // The first gap starts at the end of the operand, which ends on the next
  // line.
  // CHECK-LABEL: func.func @arms(
  // CHECK-SAME: regions = [#reussir.coverage_region<code, 0, loc("a.rr":23:1 to 29:2)>, #reussir.coverage_region<code, 1, loc("a.rr":27:14 to :19)>, #reussir.coverage_region<code, 2, loc("a.rr":26:14 to :19)>,
  // CHECK-SAME: #reussir.coverage_region<gap, 2, loc("a.rr":25:5 to 26:14)>, #reussir.coverage_region<gap, 1, loc("a.rr":26:19 to 27:14)>, #reussir.coverage_region<gap, 1, loc("a.rr":27:19 to 28:4)>]>
  func.func @arms(%n: i64, %x: i64) -> i64 {
    %tag = arith.index_cast %n : i64 to index loc("a.rr":24:9 to 25:5)
    %r = scf.index_switch %tag -> i64
    case 0 {
      %a = arith.addi %x, %x : i64 loc("a.rr":26:14 to 26:19)
      scf.yield %a : i64 loc("a.rr":26:14 to 26:19)
    }
    default {
      %m = arith.muli %x, %x : i64 loc("a.rr":27:14 to 27:19)
      scf.yield %m : i64 loc("a.rr":27:14 to 27:19)
    } loc("a.rr":24:3 to 28:4)
    return %r : i64 loc("a.rr":24:3 to 28:4)
  } loc("a.rr":23:1 to 29:2)

  // An operand op with the location of the switch is lowered as part of the
  // switch, so the scan looks through its operands.
  // CHECK-LABEL: func.func @scrutinee(
  // CHECK-SAME: #reussir.coverage_region<gap, 2, loc("a.rr":32:5 to 33:14)>
  func.func @scrutinee(%n: i64, %x: i64) -> i64 {
    %scrut = arith.addi %n, %n : i64 loc("a.rr":31:9 to 32:5)
    %tag = arith.index_cast %scrut : i64 to index loc("a.rr":31:3 to 35:4)
    %r = scf.index_switch %tag -> i64
    case 0 {
      %a = arith.addi %x, %x : i64 loc("a.rr":33:14 to 33:19)
      scf.yield %a : i64 loc("a.rr":33:14 to 33:19)
    }
    default {
      %m = arith.muli %x, %x : i64 loc("a.rr":34:14 to 34:19)
      scf.yield %m : i64 loc("a.rr":34:14 to 34:19)
    } loc("a.rr":31:3 to 35:4)
    return %r : i64 loc("a.rr":31:3 to 35:4)
  } loc("a.rr":30:1 to 36:2)

  func.func private @tick()

  // CHECK: func.func private @external(i64) -> i64{{$}}
  func.func private @external(i64) -> i64 loc("a.rr":22:1 to 22:20)
}
