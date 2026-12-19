// RUN: %reussir-opt %s --pass-pipeline='builtin.module(reussir-rc-decrement-expansion,reussir-acquire-drop-expansion,func.func(reussir-inc-dec-cancellation))' | %FileCheck %s

// A member is retained before its box is released. For a plain box, the
// retain moves into the shared path of the expanded decrement. For an atomic
// box, the retain stays before the `rc.fetch_sub`: after that release, a
// different thread can free the box and the member.

!leaf = !reussir.record<compound "Leaf" { i64 }>
!root = !reussir.record<compound "Root" { !leaf }>
!aroot = !reussir.record<compound "AtomicRoot" { !reussir.rc<!leaf atomic> }>

module attributes { dlti.dl_spec = #dlti.dl_spec<#dlti.dl_entry<i64, dense<64> : vector<2xi64>>, #dlti.dl_entry<i8, dense<8> : vector<2xi64>>> } {
  // CHECK-LABEL: func.func @keep_member_plain
  // CHECK: %[[M:.+]] = reussir.ref.load
  // CHECK-NEXT: reussir.rc.fetch(
  // CHECK: scf.if
  // CHECK-NOT: reussir.rc.dec
  // CHECK: } else {
  // CHECK: reussir.rc.inc(%[[M]] :
  func.func @keep_member_plain(%r : !reussir.rc<!root>) -> !reussir.rc<!leaf> {
    %b = reussir.rc.borrow(%r : !reussir.rc<!root>) : !reussir.ref<!root shared>
    %p = reussir.ref.project(%b : !reussir.ref<!root shared>) [0] : !reussir.ref<!reussir.rc<!leaf> shared>
    %m = reussir.ref.load(%p : !reussir.ref<!reussir.rc<!leaf> shared>) : !reussir.rc<!leaf>
    reussir.rc.inc(%m : !reussir.rc<!leaf>)
    %t = reussir.rc.dec(%r : !reussir.rc<!root>) : !reussir.nullable<!reussir.token<align: 8, size: 16>>
    return %m : !reussir.rc<!leaf>
  }

  // CHECK-LABEL: func.func @keep_member_atomic
  // CHECK: %[[M:.+]] = reussir.ref.load
  // CHECK-NEXT: reussir.rc.inc(%[[M]] :
  // CHECK-NEXT: reussir.rc.fetch_sub(%{{.+}} : !reussir.rc<!reussir.record<compound "AtomicRoot"
  // CHECK: scf.if
  // CHECK: reussir.rc.dec(%[[M]] :
  // CHECK: } else {
  // CHECK-NOT: reussir.rc.inc
  // CHECK: return
  func.func @keep_member_atomic(%r : !reussir.rc<!aroot atomic>) -> !reussir.rc<!leaf atomic> {
    %b = reussir.rc.borrow(%r : !reussir.rc<!aroot atomic>) : !reussir.ref<!aroot shared atomic>
    %p = reussir.ref.project(%b : !reussir.ref<!aroot shared atomic>) [0] : !reussir.ref<!reussir.rc<!leaf atomic> shared atomic>
    %m = reussir.ref.load(%p : !reussir.ref<!reussir.rc<!leaf atomic> shared atomic>) : !reussir.rc<!leaf atomic>
    reussir.rc.inc(%m : !reussir.rc<!leaf atomic>)
    %t = reussir.rc.dec(%r : !reussir.rc<!aroot atomic>) : !reussir.nullable<!reussir.token<align: 8, size: 16>>
    return %m : !reussir.rc<!leaf atomic>
  }
}
