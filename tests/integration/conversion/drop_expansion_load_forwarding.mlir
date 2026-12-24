// RUN: %reussir-opt %s --pass-pipeline='builtin.module(reussir-rc-decrement-expansion,reussir-acquire-drop-expansion{expand-decrement=1})' | %FileCheck %s

// Expanding the release of a uniquely owned node reloads its members to drop
// them. A member the function already loaded to retain is read from the same
// immutable storage, so the expansion reuses that load: the retain and the
// release then name one SSA value, which lets later passes pair them.

!leaf = !reussir.record<compound "Leaf" { i64 }>
!node = !reussir.record<compound "Node" { !leaf, i64 }>
!cell = !reussir.cell<!reussir.rc<!node>>

module attributes { dlti.dl_spec = #dlti.dl_spec<#dlti.dl_entry<i64, dense<64> : vector<2xi64>>, #dlti.dl_entry<i8, dense<8> : vector<2xi64>>> } {
  // CHECK-LABEL: func.func @reuse_loaded_member
  // CHECK: %[[CHILD:.+]] = reussir.ref.load
  // CHECK-NOT: reussir.ref.load
  // CHECK: reussir.rc.inc(%[[CHILD]]
  // The child's release on the unique path, expanded, reads the same load.
  // CHECK: scf.if
  // CHECK-NOT: reussir.ref.load
  // CHECK: reussir.rc.fetch(%[[CHILD]]
  func.func @reuse_loaded_member(%n: !reussir.rc<!node>) -> !reussir.rc<!leaf> {
    %b = reussir.rc.borrow(%n : !reussir.rc<!node>) : !reussir.ref<!node shared>
    %p = reussir.ref.project(%b : !reussir.ref<!node shared>) [0] : !reussir.ref<!reussir.rc<!leaf> shared>
    %c = reussir.ref.load(%p : !reussir.ref<!reussir.rc<!leaf> shared>) : !reussir.rc<!leaf>
    reussir.rc.inc(%c : !reussir.rc<!leaf>)
    %t = reussir.rc.dec(%n : !reussir.rc<!node>) : !reussir.nullable<!reussir.token<align: 8, size: 24>>
    return %c : !reussir.rc<!leaf>
  }

  // Two reads of a cell with no write between them give the same node, so the
  // member is loaded once.
  // CHECK-LABEL: func.func @reuse_member_through_cell
  // CHECK: reussir.ref.load
  // CHECK: %[[LEAF:.+]] = reussir.ref.load
  // CHECK: reussir.ref.load(%{{.+}}) : !reussir.rc<!reussir.record<compound "Node"
  // CHECK-NOT: reussir.ref.load
  // CHECK: return %[[LEAF]], %[[LEAF]]
  func.func @reuse_member_through_cell(%c: !reussir.rc<!cell>) -> (!reussir.rc<!leaf>, !reussir.rc<!leaf>) {
    %cb = reussir.rc.borrow(%c : !reussir.rc<!cell>) : !reussir.ref<!cell>
    %slot = reussir.ref.project(%cb : !reussir.ref<!cell>) [0] : !reussir.ref<!reussir.rc<!node>>
    %n0 = reussir.ref.load(%slot : !reussir.ref<!reussir.rc<!node>>) : !reussir.rc<!node>
    %b0 = reussir.rc.borrow(%n0 : !reussir.rc<!node>) : !reussir.ref<!node shared>
    %p0 = reussir.ref.project(%b0 : !reussir.ref<!node shared>) [0] : !reussir.ref<!reussir.rc<!leaf> shared>
    %l0 = reussir.ref.load(%p0 : !reussir.ref<!reussir.rc<!leaf> shared>) : !reussir.rc<!leaf>
    %n1 = reussir.ref.load(%slot : !reussir.ref<!reussir.rc<!node>>) : !reussir.rc<!node>
    %b1 = reussir.rc.borrow(%n1 : !reussir.rc<!node>) : !reussir.ref<!node shared>
    %p1 = reussir.ref.project(%b1 : !reussir.ref<!node shared>) [0] : !reussir.ref<!reussir.rc<!leaf> shared>
    %l1 = reussir.ref.load(%p1 : !reussir.ref<!reussir.rc<!leaf> shared>) : !reussir.rc<!leaf>
    return %l0, %l1 : !reussir.rc<!leaf>, !reussir.rc<!leaf>
  }

  // A store to the cell between the reads replaces the node: the member of the
  // new node is loaded too.
  // CHECK-LABEL: func.func @reload_member_after_cell_store
  // CHECK: reussir.ref.load
  // CHECK: %[[OLD:.+]] = reussir.ref.load
  // CHECK: memref.store
  // CHECK: reussir.ref.load
  // CHECK: %[[NEW:.+]] = reussir.ref.load
  // CHECK: return %[[OLD]], %[[NEW]]
  func.func @reload_member_after_cell_store(%c: !reussir.rc<!cell>, %new: !reussir.rc<!node>) -> (!reussir.rc<!leaf>, !reussir.rc<!leaf>) {
    %cb = reussir.rc.borrow(%c : !reussir.rc<!cell>) : !reussir.ref<!cell>
    %slot = reussir.ref.project(%cb : !reussir.ref<!cell>) [0] : !reussir.ref<!reussir.rc<!node>>
    %n0 = reussir.ref.load(%slot : !reussir.ref<!reussir.rc<!node>>) : !reussir.rc<!node>
    %b0 = reussir.rc.borrow(%n0 : !reussir.rc<!node>) : !reussir.ref<!node shared>
    %p0 = reussir.ref.project(%b0 : !reussir.ref<!node shared>) [0] : !reussir.ref<!reussir.rc<!leaf> shared>
    %l0 = reussir.ref.load(%p0 : !reussir.ref<!reussir.rc<!leaf> shared>) : !reussir.rc<!leaf>
    %view = reussir.ref.to_memref(%slot : !reussir.ref<!reussir.rc<!node>>) : memref<!reussir.rc<!node>>
    memref.store %new, %view[] : memref<!reussir.rc<!node>>
    %n1 = reussir.ref.load(%slot : !reussir.ref<!reussir.rc<!node>>) : !reussir.rc<!node>
    %b1 = reussir.rc.borrow(%n1 : !reussir.rc<!node>) : !reussir.ref<!node shared>
    %p1 = reussir.ref.project(%b1 : !reussir.ref<!node shared>) [0] : !reussir.ref<!reussir.rc<!leaf> shared>
    %l1 = reussir.ref.load(%p1 : !reussir.ref<!reussir.rc<!leaf> shared>) : !reussir.rc<!leaf>
    return %l0, %l1 : !reussir.rc<!leaf>, !reussir.rc<!leaf>
  }
}
