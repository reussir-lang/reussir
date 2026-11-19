// REQUIRES: rcgmp
// RUN: %reussir-opt %s --pass-pipeline='builtin.module(reussir-acquire-drop-expansion,func.func(reussir-inc-dec-cancellation))' | %FileCheck %s

// A by-value record consumed by extracting its members retains each integer
// member on its extract, and the record's drop expands to a release of each
// member read back through the record's spill:
//
//   %m = record.extract %t[0] ; rcgmp.retain %m
//   ref.drop(ref.spilled %t)  ; expands to rcgmp.release of
//                             ;   ref.load(ref.project(ref.spilled %t, [0]))
//
// Both read the same member, so the retain and the release cancel, as for an
// rc member (inc_dec_cancellation_through_spilled_extract.mlir).

!t4 = !reussir.record<compound "T4" [value] {!rcgmp.mpz, !rcgmp.mpz, !rcgmp.mpz, !rcgmp.mpz}>
!tuple = !reussir.record<compound  [value] {!rcgmp.mpz, !rcgmp.mpz}>
!mixed = !reussir.record<compound "Mixed" [value] {!rcgmp.mpz, i64, !rcgmp.mpz}>
!pair = !reussir.record<compound "Pair" [value] {!rcgmp.mpz, !rcgmp.mpz}>

module attributes { dlti.dl_spec = #dlti.dl_spec<#dlti.dl_entry<i64, dense<64> : vector<2xi64>>, #dlti.dl_entry<i8, dense<8> : vector<2xi64>>> } {
  func.func private @use4(!rcgmp.mpz, !rcgmp.mpz, !rcgmp.mpz, !rcgmp.mpz) -> !rcgmp.mpz
  func.func private @use2(!rcgmp.mpz, !rcgmp.mpz) -> !rcgmp.mpz
  func.func private @consume(!rcgmp.mpz)
  func.func private @peek(!reussir.ref<!pair>)

  // Every member is extracted and the record dropped: nothing is left.
  // CHECK-LABEL: func.func @record_members
  // CHECK-NOT: rcgmp.retain
  // CHECK-NOT: rcgmp.release
  // CHECK: return
  func.func @record_members(%t : !t4) -> !rcgmp.mpz {
    %a = reussir.record.extract(%t : !t4) [0] : !rcgmp.mpz
    rcgmp.retain %a : !rcgmp.mpz
    %b = reussir.record.extract(%t : !t4) [1] : !rcgmp.mpz
    rcgmp.retain %b : !rcgmp.mpz
    %c = reussir.record.extract(%t : !t4) [2] : !rcgmp.mpz
    rcgmp.retain %c : !rcgmp.mpz
    %d = reussir.record.extract(%t : !t4) [3] : !rcgmp.mpz
    rcgmp.retain %d : !rcgmp.mpz
    %s = reussir.ref.spilled(%t : !t4) : !reussir.ref<!t4>
    reussir.ref.drop(%s : !reussir.ref<!t4>)
    %r = func.call @use4(%a, %b, %c, %d) : (!rcgmp.mpz, !rcgmp.mpz, !rcgmp.mpz, !rcgmp.mpz) -> !rcgmp.mpz
    return %r : !rcgmp.mpz
  }

  // A destructured tuple is an anonymous by-value record.
  // CHECK-LABEL: func.func @tuple_members
  // CHECK-NOT: rcgmp.retain
  // CHECK-NOT: rcgmp.release
  // CHECK: return
  func.func @tuple_members(%t : !tuple) -> !rcgmp.mpz {
    %a = reussir.record.extract(%t : !tuple) [0] : !rcgmp.mpz
    rcgmp.retain %a : !rcgmp.mpz
    %b = reussir.record.extract(%t : !tuple) [1] : !rcgmp.mpz
    rcgmp.retain %b : !rcgmp.mpz
    %s = reussir.ref.spilled(%t : !tuple) : !reussir.ref<!tuple>
    reussir.ref.drop(%s : !reussir.ref<!tuple>)
    %r = func.call @use2(%a, %b) : (!rcgmp.mpz, !rcgmp.mpz) -> !rcgmp.mpz
    return %r : !rcgmp.mpz
  }

  // A trivial member between the integers releases nothing.
  // CHECK-LABEL: func.func @mixed_members
  // CHECK-NOT: rcgmp.retain
  // CHECK-NOT: rcgmp.release
  // CHECK: return
  func.func @mixed_members(%t : !mixed) -> !rcgmp.mpz {
    %a = reussir.record.extract(%t : !mixed) [0] : !rcgmp.mpz
    rcgmp.retain %a : !rcgmp.mpz
    %c = reussir.record.extract(%t : !mixed) [2] : !rcgmp.mpz
    rcgmp.retain %c : !rcgmp.mpz
    %s = reussir.ref.spilled(%t : !mixed) : !reussir.ref<!mixed>
    reussir.ref.drop(%s : !reussir.ref<!mixed>)
    %r = func.call @use2(%a, %c) : (!rcgmp.mpz, !rcgmp.mpz) -> !rcgmp.mpz
    return %r : !rcgmp.mpz
  }

  // Only the extracted member's retain has a partner: the other member's
  // release stays.
  // CHECK-LABEL: func.func @one_member
  // CHECK-NOT: rcgmp.retain
  // CHECK: reussir.ref.project({{.*}}) [1]
  // CHECK-NEXT: %[[F1:.+]] = reussir.ref.load
  // CHECK-NEXT: rcgmp.release %[[F1]]
  // CHECK-NOT: rcgmp.release
  // CHECK: return
  func.func @one_member(%t : !pair) -> !rcgmp.mpz {
    %a = reussir.record.extract(%t : !pair) [0] : !rcgmp.mpz
    rcgmp.retain %a : !rcgmp.mpz
    %s = reussir.ref.spilled(%t : !pair) : !reussir.ref<!pair>
    reussir.ref.drop(%s : !reussir.ref<!pair>)
    return %a : !rcgmp.mpz
  }

  // A member used twice is retained twice; the record's drop pays for one of
  // the retains only.
  // CHECK-LABEL: func.func @member_twice
  // CHECK: %[[A:.+]] = reussir.record.extract
  // CHECK-NEXT: rcgmp.retain %[[A]]
  // CHECK-NOT: rcgmp.retain
  // CHECK: reussir.ref.project({{.*}}) [1]
  // CHECK-NEXT: %[[F1:.+]] = reussir.ref.load
  // CHECK-NEXT: rcgmp.release %[[F1]]
  // CHECK-NOT: rcgmp.release
  // CHECK: return
  func.func @member_twice(%t : !pair) -> !rcgmp.mpz {
    %a = reussir.record.extract(%t : !pair) [0] : !rcgmp.mpz
    rcgmp.retain %a : !rcgmp.mpz
    rcgmp.retain %a : !rcgmp.mpz
    %s = reussir.ref.spilled(%t : !pair) : !reussir.ref<!pair>
    reussir.ref.drop(%s : !reussir.ref<!pair>)
    %r = func.call @use2(%a, %a) : (!rcgmp.mpz, !rcgmp.mpz) -> !rcgmp.mpz
    return %r : !rcgmp.mpz
  }

  // Of the operations that write memory the scan passes only the record's
  // spill: a new integer from an i64 stops it, and the pair stays.
  // CHECK-LABEL: func.func @fresh_result_between
  // CHECK: rcgmp.retain
  // CHECK: rcgmp.extui
  // CHECK-COUNT-2: rcgmp.release
  // CHECK: return
  func.func @fresh_result_between(%t : !pair, %i : i64) -> !rcgmp.mpz {
    %a = reussir.record.extract(%t : !pair) [0] : !rcgmp.mpz
    rcgmp.retain %a : !rcgmp.mpz
    %n = rcgmp.extui %i : i64 to !rcgmp.mpz
    %s = reussir.ref.spilled(%t : !pair) : !reussir.ref<!pair>
    reussir.ref.drop(%s : !reussir.ref<!pair>)
    %r = func.call @use2(%a, %n) : (!rcgmp.mpz, !rcgmp.mpz) -> !rcgmp.mpz
    return %r : !rcgmp.mpz
  }

  // So does an operation with a fresh result that consumes other words.
  // CHECK-LABEL: func.func @fresh_result_consumed_operands
  // CHECK: rcgmp.retain
  // CHECK: rcgmp.addi
  // CHECK-COUNT-2: rcgmp.release
  // CHECK: return
  func.func @fresh_result_consumed_operands(%t : !pair, %x : !rcgmp.mpz, %y : !rcgmp.mpz) -> !rcgmp.mpz {
    %a = reussir.record.extract(%t : !pair) [0] : !rcgmp.mpz
    rcgmp.retain %a : !rcgmp.mpz
    %n = rcgmp.addi %x, %y : !rcgmp.mpz
    %s = reussir.ref.spilled(%t : !pair) : !reussir.ref<!pair>
    reussir.ref.drop(%s : !reussir.ref<!pair>)
    %r = func.call @use2(%a, %n) : (!rcgmp.mpz, !rcgmp.mpz) -> !rcgmp.mpz
    return %r : !rcgmp.mpz
  }

  // And an operation that frees other memory.
  // CHECK-LABEL: func.func @free_between
  // CHECK: rcgmp.retain
  // CHECK: reussir.token.free
  // CHECK-COUNT-2: rcgmp.release
  // CHECK: return
  func.func @free_between(%t : !pair, %k : !reussir.token<align : 8, size : 16>) -> !rcgmp.mpz {
    %a = reussir.record.extract(%t : !pair) [0] : !rcgmp.mpz
    rcgmp.retain %a : !rcgmp.mpz
    reussir.token.free(%k : !reussir.token<align : 8, size : 16>)
    %s = reussir.ref.spilled(%t : !pair) : !reussir.ref<!pair>
    reussir.ref.drop(%s : !reussir.ref<!pair>)
    return %a : !rcgmp.mpz
  }

  // The member escapes into a call before the record's drop: the call may
  // consume it, so the pair stays.
  // CHECK-LABEL: func.func @member_escapes
  // CHECK: rcgmp.retain
  // CHECK: call @consume
  // CHECK: rcgmp.release
  // CHECK: rcgmp.release
  func.func @member_escapes(%t : !pair) {
    %a = reussir.record.extract(%t : !pair) [0] : !rcgmp.mpz
    rcgmp.retain %a : !rcgmp.mpz
    func.call @consume(%a) : (!rcgmp.mpz) -> ()
    %s = reussir.ref.spilled(%t : !pair) : !reussir.ref<!pair>
    reussir.ref.drop(%s : !reussir.ref<!pair>)
    return
  }

  // The record escapes into a call before its drop: the pair stays.
  // CHECK-LABEL: func.func @record_escapes
  // CHECK: rcgmp.retain
  // CHECK: call @peek
  // CHECK: rcgmp.release
  // CHECK: rcgmp.release
  func.func @record_escapes(%t : !pair) -> !rcgmp.mpz {
    %a = reussir.record.extract(%t : !pair) [0] : !rcgmp.mpz
    rcgmp.retain %a : !rcgmp.mpz
    %s = reussir.ref.spilled(%t : !pair) : !reussir.ref<!pair>
    func.call @peek(%s) : (!reussir.ref<!pair>) -> ()
    reussir.ref.drop(%s : !reussir.ref<!pair>)
    return %a : !rcgmp.mpz
  }

  // Consuming the member before the record's drop could update it in place
  // once the retain is gone, while the record still holds it and is read
  // again: the pair stays.
  // CHECK-LABEL: func.func @member_consumed_before_drop
  // CHECK: rcgmp.retain
  // CHECK: rcgmp.addi
  // CHECK: rcgmp.cmpi
  // CHECK-COUNT-3: rcgmp.release
  // CHECK: return
  func.func @member_consumed_before_drop(%t : !pair, %x : !rcgmp.mpz) -> i1 {
    %a = reussir.record.extract(%t : !pair) [0] : !rcgmp.mpz
    rcgmp.retain %a : !rcgmp.mpz
    %n = rcgmp.addi %a, %x : !rcgmp.mpz
    %a2 = reussir.record.extract(%t : !pair) [0] : !rcgmp.mpz
    %eq = rcgmp.cmpi eq, %n, %a2 : !rcgmp.mpz
    rcgmp.release %n : !rcgmp.mpz
    %s = reussir.ref.spilled(%t : !pair) : !reussir.ref<!pair>
    reussir.ref.drop(%s : !reussir.ref<!pair>)
    return %eq : i1
  }

  // The dropped record is another record: its members are unrelated.
  // CHECK-LABEL: func.func @other_record
  // CHECK: rcgmp.retain
  // CHECK: rcgmp.release
  // CHECK: rcgmp.release
  func.func @other_record(%t : !pair, %u : !pair) -> !rcgmp.mpz {
    %a = reussir.record.extract(%t : !pair) [0] : !rcgmp.mpz
    rcgmp.retain %a : !rcgmp.mpz
    %s = reussir.ref.spilled(%u : !pair) : !reussir.ref<!pair>
    reussir.ref.drop(%s : !reussir.ref<!pair>)
    return %a : !rcgmp.mpz
  }

  // Another field of the record: its release is not the member's.
  // CHECK-LABEL: func.func @other_field
  // CHECK: rcgmp.retain
  // CHECK: rcgmp.release
  func.func @other_field(%t : !pair) -> !rcgmp.mpz {
    %b = reussir.record.extract(%t : !pair) [1] : !rcgmp.mpz
    rcgmp.retain %b : !rcgmp.mpz
    %s = reussir.ref.spilled(%t : !pair) : !reussir.ref<!pair>
    %p = reussir.ref.project(%s : !reussir.ref<!pair>) [0] : !reussir.ref<!rcgmp.mpz>
    %f = reussir.ref.load(%p : !reussir.ref<!rcgmp.mpz>) : !rcgmp.mpz
    rcgmp.release %f : !rcgmp.mpz
    return %b : !rcgmp.mpz
  }
}
