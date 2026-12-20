// RUN: %reussir-opt %s --reussir-inc-dec-cancellation | %FileCheck %s

// A `while` condition that matches on the first of two counted state members
// retains both members and releases the second one before the match. The scan
// for the first retain stops at that release. The pair on the second member
// cancels, and a further round then cancels the first retain into the match.

!list_ = !reussir.record<variant "List" incomplete>
!list_nil = !reussir.record<compound "List::Nil" [value] { }>
!list_cons = !reussir.record<compound "List::Cons" [value]{ i64, !list_ }>
!list = !reussir.record<variant "List" { !list_nil, !list_cons }>
!rc = !reussir.rc<!list>
!token = !reussir.nullable<!reussir.token<align: 8, size: 24>>

module {
  // CHECK-LABEL: func.func @second_member_pair_cancels_first(
  // CHECK-NOT: reussir.rc.inc
  // CHECK-NOT: reussir.rc.dec
  // CHECK: return
  func.func @second_member_pair_cancels_first(%xs: !rc, %acc: !rc) -> i1 {
    reussir.rc.inc(%xs : !rc)
    reussir.rc.inc(%acc : !rc)
    reussir.rc.dec(%acc : !rc)
    %ref = reussir.rc.borrow(%xs : !rc) : !reussir.ref<!list shared>
    %r = reussir.record.dispatch(%ref : !reussir.ref<!list shared>) -> i1 {
      [0] -> {
      ^bb0(%nil: !reussir.ref<!list_nil shared>):
        %t = reussir.rc.dec(%xs : !rc) : !token {boundMembers = array<i64>, destructureTag = 0 : index}
        %false = arith.constant false
        reussir.scf.yield %false : i1
      }
      [1] -> {
      ^bb0(%cons: !reussir.ref<!list_cons shared>):
        %t = reussir.rc.dec(%xs : !rc) : !token {boundMembers = array<i64>, destructureTag = 1 : index}
        %true = arith.constant true
        reussir.scf.yield %true : i1
      }
    }
    return %r : i1
  }

  // The two members can be the same box. A release of the second member that
  // no retain pays for stays a barrier: it may free the first member's box if
  // the retain is removed.
  // CHECK-LABEL: func.func @unpaired_release_stays_barrier(
  // CHECK: reussir.rc.inc(%arg0
  // CHECK-NEXT: reussir.rc.dec(%arg1
  // CHECK: reussir.record.dispatch
  // CHECK: reussir.rc.dec(%arg0
  // CHECK: reussir.rc.dec(%arg0
  func.func @unpaired_release_stays_barrier(%xs: !rc, %acc: !rc) -> i1 {
    reussir.rc.inc(%xs : !rc)
    reussir.rc.dec(%acc : !rc)
    %ref = reussir.rc.borrow(%xs : !rc) : !reussir.ref<!list shared>
    %r = reussir.record.dispatch(%ref : !reussir.ref<!list shared>) -> i1 {
      [0] -> {
      ^bb0(%nil: !reussir.ref<!list_nil shared>):
        %t = reussir.rc.dec(%xs : !rc) : !token {boundMembers = array<i64>, destructureTag = 0 : index}
        %false = arith.constant false
        reussir.scf.yield %false : i1
      }
      [1] -> {
      ^bb0(%cons: !reussir.ref<!list_cons shared>):
        %t = reussir.rc.dec(%xs : !rc) : !token {boundMembers = array<i64>, destructureTag = 1 : index}
        %true = arith.constant true
        reussir.scf.yield %true : i1
      }
    }
    return %r : i1
  }
}
