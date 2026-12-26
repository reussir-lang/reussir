// RUN: %reussir-opt %s --reussir-inc-dec-cancellation | %FileCheck %s
// RUN: %reussir-opt %s --pass-pipeline='builtin.module(reussir-rc-decrement-expansion,reussir-acquire-drop-expansion,func.func(reussir-inc-dec-cancellation))' | %FileCheck %s --check-prefix=EXPANDED

// A manual retain releases nothing, so a different retain moves past it and
// a retain and a release on its two sides cancel. A manual release stops
// the scan as each release does. No manual count change goes away or pairs
// with a different count change.

!leaf = !reussir.record<compound "Leaf" { i64 }>
!y = !reussir.rc<!leaf>
!x = !reussir.rc<i64>
!root = !reussir.record<compound "Root" { !leaf }>
!m = !reussir.rc<!reussir.record<compound "ALeaf" { i64 }> atomic>
!aroot = !reussir.record<compound "AtomicRoot" { !m }>
!pair = !reussir.record<compound "Pair" [value] { !m, !m }>

module attributes { dlti.dl_spec = #dlti.dl_spec<#dlti.dl_entry<i64, dense<64> : vector<2xi64>>, #dlti.dl_entry<i8, dense<8> : vector<2xi64>>> } {
  // The retain and the release of `%y` cancel across the manual retain of a
  // different object.
  // CHECK-LABEL: func.func @pair_across_manual_retain
  // CHECK-NEXT: reussir.rc.inc(%{{.+}} : !reussir.rc<i64>) {unsafe}
  // CHECK-NEXT: return
  func.func @pair_across_manual_retain(%y : !y, %x : !x) {
    reussir.rc.inc(%y : !y)
    reussir.rc.inc(%x : !x) {unsafe}
    %t = reussir.rc.dec(%y : !y) : !reussir.nullable<!reussir.token<align: 8, size: 16>>
    return
  }

  // A manual release stops the scan: the retain and the release of `%y`
  // stay.
  // CHECK-LABEL: func.func @pair_across_manual_release
  // CHECK-NEXT: reussir.rc.inc(%[[Y:.+]] : !reussir.rc<!reussir.record<compound "Leaf"
  // CHECK-NEXT: reussir.rc.dec(%{{.+}} : !reussir.rc<i64>) {unsafe}
  // CHECK-NEXT: reussir.rc.dec(%[[Y]] :
  func.func @pair_across_manual_release(%y : !y, %x : !x) {
    reussir.rc.inc(%y : !y)
    reussir.rc.dec(%x : !x) {unsafe}
    %t = reussir.rc.dec(%y : !y) : !reussir.nullable<!reussir.token<align: 8, size: 16>>
    return
  }

  // A manual retain does not cancel with a release of the same object.
  // CHECK-LABEL: func.func @manual_retain_then_release
  // CHECK-NEXT: reussir.rc.inc(%[[Y:.+]] : {{.+}}) {unsafe}
  // CHECK-NEXT: reussir.rc.dec(%[[Y]] :
  func.func @manual_retain_then_release(%y : !y) {
    reussir.rc.inc(%y : !y) {unsafe}
    %t = reussir.rc.dec(%y : !y) : !reussir.nullable<!reussir.token<align: 8, size: 16>>
    return
  }

  // A retain does not cancel with a manual release of the same object.
  // CHECK-LABEL: func.func @retain_then_manual_release
  // CHECK-NEXT: reussir.rc.inc(%[[Y:.+]] :
  // CHECK-NEXT: reussir.rc.dec(%[[Y]] : {{.+}}) {unsafe}
  func.func @retain_then_manual_release(%y : !y) {
    reussir.rc.inc(%y : !y)
    reussir.rc.dec(%y : !y) {unsafe}
    return
  }

  // The retain of a member goes into the else region of the expanded
  // decrement of a plain box, past the manual retain.
  // EXPANDED-LABEL: func.func @member_past_manual_retain
  // EXPANDED: %[[M:.+]] = reussir.ref.load
  // EXPANDED-NEXT: reussir.rc.inc(%{{.+}} : !reussir.rc<i64>) {unsafe}
  // EXPANDED-NEXT: reussir.rc.fetch(
  // EXPANDED: scf.if
  // EXPANDED-NOT: reussir.rc.dec
  // EXPANDED: } else {
  // EXPANDED: reussir.rc.inc(%[[M]] :
  // EXPANDED: return
  func.func @member_past_manual_retain(%r : !reussir.rc<!root>, %x : !x) -> !y {
    %b = reussir.rc.borrow(%r : !reussir.rc<!root>) : !reussir.ref<!root shared>
    %p = reussir.ref.project(%b : !reussir.ref<!root shared>) [0] : !reussir.ref<!y shared>
    %m = reussir.ref.load(%p : !reussir.ref<!y shared>) : !y
    reussir.rc.inc(%m : !y)
    reussir.rc.inc(%x : !x) {unsafe}
    %t = reussir.rc.dec(%r : !reussir.rc<!root>) : !reussir.nullable<!reussir.token<align: 8, size: 16>>
    return %m : !y
  }

  // The retain goes into the branch that does not release the object, past
  // the manual retain.
  // CHECK-LABEL: func.func @branch_past_manual_retain
  // CHECK-NEXT: reussir.rc.inc(%{{.+}} : !reussir.rc<i64>) {unsafe}
  // CHECK-NEXT: scf.if
  // CHECK-NEXT: } else {
  // CHECK-NEXT: reussir.rc.inc(%{{.+}} : !reussir.rc<!reussir.record<compound "Leaf"
  // CHECK: return
  func.func @branch_past_manual_retain(%y : !y, %x : !x, %c : i1) {
    reussir.rc.inc(%y : !y)
    reussir.rc.inc(%x : !x) {unsafe}
    scf.if %c {
      %t = reussir.rc.dec(%y : !y) : !reussir.nullable<!reussir.token<align: 8, size: 16>>
    } else {
      %u = reussir.rc.borrow(%y : !y) : !reussir.ref<!leaf shared>
    }
    return
  }

  // A manual retain keeps the count bound of a different object: the second
  // retain of the member still makes the bound two, and one retain goes
  // into the else region of the atomic box.
  // EXPANDED-LABEL: func.func @bound_past_manual_retain
  // EXPANDED: %[[M:.+]] = reussir.ref.load
  // EXPANDED-NEXT: reussir.rc.inc(%{{.+}} : !reussir.rc<i64>) {unsafe}
  // EXPANDED-NEXT: reussir.rc.inc(%[[M]] :
  // EXPANDED-NEXT: reussir.rc.fetch_sub(
  // EXPANDED: scf.if
  // EXPANDED-NOT: reussir.rc.dec
  // EXPANDED: } else {
  // EXPANDED: reussir.rc.inc(%[[M]] :
  // EXPANDED-NEXT: scf.yield
  // EXPANDED: return
  func.func @bound_past_manual_retain(%r : !reussir.rc<!aroot atomic>, %x : !x) -> !pair {
    %b = reussir.rc.borrow(%r : !reussir.rc<!aroot atomic>) : !reussir.ref<!aroot shared atomic>
    %p = reussir.ref.project(%b : !reussir.ref<!aroot shared atomic>) [0] : !reussir.ref<!m shared atomic>
    %m = reussir.ref.load(%p : !reussir.ref<!m shared atomic>) : !m
    reussir.rc.inc(%m : !m)
    reussir.rc.inc(%x : !x) {unsafe}
    reussir.rc.inc(%m : !m)
    %t = reussir.rc.dec(%r : !reussir.rc<!aroot atomic>) : !reussir.nullable<!reussir.token<align: 8, size: 16>>
    %v = reussir.record.compound(%m, %m : !m, !m) : !pair
    return %v : !pair
  }

  // A manual release clears the count bound: the retain of the member stays
  // before the release of the atomic box.
  // EXPANDED-LABEL: func.func @bound_across_manual_release
  // EXPANDED: %[[M:.+]] = reussir.ref.load
  // EXPANDED-NEXT: reussir.rc.inc(%[[M]] :
  // EXPANDED-NEXT: reussir.rc.dec(%{{.+}} : !reussir.rc<i64>) {unsafe}
  // EXPANDED-NEXT: reussir.rc.inc(%[[M]] :
  // EXPANDED-NEXT: reussir.rc.fetch_sub(%{{.+}} : !reussir.rc<!reussir.record<compound "AtomicRoot"
  // EXPANDED: scf.if
  // EXPANDED: reussir.rc.dec(%[[M]] :
  // EXPANDED: } else {
  // EXPANDED-NOT: reussir.rc.inc
  // EXPANDED: return
  func.func @bound_across_manual_release(%r : !reussir.rc<!aroot atomic>, %x : !x) -> !pair {
    %b = reussir.rc.borrow(%r : !reussir.rc<!aroot atomic>) : !reussir.ref<!aroot shared atomic>
    %p = reussir.ref.project(%b : !reussir.ref<!aroot shared atomic>) [0] : !reussir.ref<!m shared atomic>
    %m = reussir.ref.load(%p : !reussir.ref<!m shared atomic>) : !m
    reussir.rc.inc(%m : !m)
    reussir.rc.dec(%x : !x) {unsafe}
    reussir.rc.inc(%m : !m)
    %t = reussir.rc.dec(%r : !reussir.rc<!aroot atomic>) : !reussir.nullable<!reussir.token<align: 8, size: 16>>
    %v = reussir.record.compound(%m, %m : !m, !m) : !pair
    return %v : !pair
  }
}
