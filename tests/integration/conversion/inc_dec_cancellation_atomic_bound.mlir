// RUN: %reussir-opt %s --pass-pipeline='builtin.module(reussir-rc-decrement-expansion,reussir-acquire-drop-expansion,func.func(reussir-inc-dec-cancellation))' | %FileCheck %s

// A retain of a member goes into the else region of the expanded decrement
// of its atomic box only when the count of the member stays positive without
// it. Each function is one case of that rule.

!leaf = !reussir.record<compound "Leaf" { i64 }>
!m = !reussir.rc<!leaf atomic>
!root = !reussir.record<compound "Root" { !m }>
!r = !reussir.rc<!root atomic>
!pair = !reussir.record<compound "Pair" [value] { !m, !m }>
!root2 = !reussir.record<compound "Root2" { !m, !m }>
!wrap = !reussir.record<compound "Wrap" { !m }>
!out = !reussir.record<compound "Out" [value] { !reussir.rc<!wrap atomic>, !m }>
!grand = !reussir.record<compound "Grand" { !r }>
!out2 = !reussir.record<compound "Out2" [value] { !reussir.rc<!grand atomic>, !m }>
!node = !reussir.record<compound "Node" { i64, !reussir.rc<!reussir.record<compound "Node"> atomic> }>
!n = !reussir.rc<!node atomic>
!npair = !reussir.record<compound "NodePair" [value] { !n, !n }>
!plain = !reussir.record<compound "PlainRoot" { !leaf }>

module attributes { dlti.dl_spec = #dlti.dl_spec<#dlti.dl_entry<i64, dense<64> : vector<2xi64>>, #dlti.dl_entry<i8, dense<8> : vector<2xi64>>> } {
  func.func private @opaque()

  // The function holds two references to the member before the release.
  // One retain moves into the else region.
  // CHECK-LABEL: func.func @two_retains_before
  // CHECK: %[[M:.+]] = reussir.ref.load
  // CHECK-NEXT: reussir.rc.inc(%[[M]] :
  // CHECK-NEXT: reussir.rc.fetch_sub(
  // CHECK: scf.if
  // CHECK-NOT: reussir.rc.dec
  // CHECK: } else {
  // CHECK: reussir.rc.inc(%[[M]] :
  // CHECK-NEXT: scf.yield
  // CHECK-NOT: reussir.rc.inc
  // CHECK: return
  func.func @two_retains_before(%r : !r) -> !pair {
    %b = reussir.rc.borrow(%r : !r) : !reussir.ref<!root shared atomic>
    %p = reussir.ref.project(%b : !reussir.ref<!root shared atomic>) [0] : !reussir.ref<!m shared atomic>
    %m = reussir.ref.load(%p : !reussir.ref<!m shared atomic>) : !m
    reussir.rc.inc(%m : !m)
    reussir.rc.inc(%m : !m)
    %t = reussir.rc.dec(%r : !r) : !reussir.nullable<!reussir.token<align: 8, size: 16>>
    %v = reussir.record.compound(%m, %m : !m, !m) : !pair
    return %v : !pair
  }

  // Only one release is in the then region, so only one of three retains
  // moves.
  // CHECK-LABEL: func.func @three_retains_before
  // CHECK: %[[M:.+]] = reussir.ref.load
  // CHECK-NEXT: reussir.rc.inc(%[[M]] :
  // CHECK-NEXT: reussir.rc.inc(%[[M]] :
  // CHECK-NEXT: reussir.rc.fetch_sub(
  // CHECK: scf.if
  // CHECK-NOT: reussir.rc.dec
  // CHECK: } else {
  // CHECK: reussir.rc.inc(%[[M]] :
  // CHECK-NEXT: scf.yield
  // CHECK: return
  func.func @three_retains_before(%r : !r) -> !pair {
    %b = reussir.rc.borrow(%r : !r) : !reussir.ref<!root shared atomic>
    %p = reussir.ref.project(%b : !reussir.ref<!root shared atomic>) [0] : !reussir.ref<!m shared atomic>
    %m = reussir.ref.load(%p : !reussir.ref<!m shared atomic>) : !m
    reussir.rc.inc(%m : !m)
    reussir.rc.inc(%m : !m)
    reussir.rc.inc(%m : !m)
    %t = reussir.rc.dec(%r : !r) : !reussir.nullable<!reussir.token<align: 8, size: 16>>
    %v = reussir.record.compound(%m, %m : !m, !m) : !pair
    return %v : !pair
  }

  // The second retain comes after the release. It moves into the else
  // region and the release of the member goes away.
  // CHECK-LABEL: func.func @retain_after_release
  // CHECK: %[[M:.+]] = reussir.ref.load
  // CHECK-NEXT: reussir.rc.inc(%[[M]] :
  // CHECK-NEXT: reussir.rc.fetch_sub(
  // CHECK: scf.if
  // CHECK-NOT: reussir.rc.dec
  // CHECK: } else {
  // CHECK: reussir.rc.inc(%[[M]] :
  // CHECK-NEXT: scf.yield
  // CHECK-NOT: reussir.rc.inc
  // CHECK: return
  func.func @retain_after_release(%r : !r) -> !pair {
    %b = reussir.rc.borrow(%r : !r) : !reussir.ref<!root shared atomic>
    %p = reussir.ref.project(%b : !reussir.ref<!root shared atomic>) [0] : !reussir.ref<!m shared atomic>
    %m = reussir.ref.load(%p : !reussir.ref<!m shared atomic>) : !m
    reussir.rc.inc(%m : !m)
    %t = reussir.rc.dec(%r : !r) : !reussir.nullable<!reussir.token<align: 8, size: 16>>
    reussir.rc.inc(%m : !m)
    %v = reussir.record.compound(%m, %m : !m, !m) : !pair
    return %v : !pair
  }

  // The first reference goes into a new box that the function keeps. The
  // count of the member stays at two.
  // CHECK-LABEL: func.func @member_in_new_box
  // CHECK: %[[M:.+]] = reussir.ref.load
  // CHECK: reussir.rc.create
  // CHECK-NEXT: reussir.rc.inc(%[[M]] :
  // CHECK-NEXT: reussir.rc.fetch_sub(
  // CHECK: scf.if
  // CHECK-NOT: reussir.rc.dec
  // CHECK: } else {
  // CHECK: reussir.rc.inc(%[[M]] :
  // CHECK-NEXT: scf.yield
  // CHECK: return
  func.func @member_in_new_box(%r : !r) -> !out {
    %b = reussir.rc.borrow(%r : !r) : !reussir.ref<!root shared atomic>
    %p = reussir.ref.project(%b : !reussir.ref<!root shared atomic>) [0] : !reussir.ref<!m shared atomic>
    %m = reussir.ref.load(%p : !reussir.ref<!m shared atomic>) : !m
    reussir.rc.inc(%m : !m)
    %w = reussir.record.compound(%m : !m) : !wrap
    %box = reussir.rc.create value(%w : !wrap) : !reussir.rc<!wrap atomic>
    reussir.rc.inc(%m : !m)
    %t = reussir.rc.dec(%r : !r) : !reussir.nullable<!reussir.token<align: 8, size: 16>>
    %v = reussir.record.compound(%box, %m : !reussir.rc<!wrap atomic>, !m) : !out
    return %v : !out
  }

  // The function holds two references to the box, so the box keeps its
  // reference to the member after the release.
  // CHECK-LABEL: func.func @box_held_twice
  // CHECK: reussir.rc.inc(%{{.+}} : !reussir.rc<!reussir.record<compound "Root"
  // CHECK: %[[M:.+]] = reussir.ref.load
  // CHECK-NEXT: reussir.rc.fetch_sub(
  // CHECK: scf.if
  // CHECK-NOT: reussir.rc.dec
  // CHECK: } else {
  // CHECK: reussir.rc.inc(%[[M]] :
  // CHECK-NEXT: scf.yield
  // CHECK: return
  func.func @box_held_twice(%r : !r) -> !m {
    reussir.rc.inc(%r : !r)
    %b = reussir.rc.borrow(%r : !r) : !reussir.ref<!root shared atomic>
    %p = reussir.ref.project(%b : !reussir.ref<!root shared atomic>) [0] : !reussir.ref<!m shared atomic>
    %m = reussir.ref.load(%p : !reussir.ref<!m shared atomic>) : !m
    reussir.rc.inc(%m : !m)
    %t = reussir.rc.dec(%r : !r) : !reussir.nullable<!reussir.token<align: 8, size: 16>>
    return %m : !m
  }

  // The box is a member of a borrowed parameter, so the box stays alive.
  // CHECK-LABEL: func.func private @box_of_borrowed_parameter
  // CHECK: %[[M:.+]] = reussir.ref.load(%{{.+}} : !reussir.ref<!reussir.rc<!reussir.record<compound "Leaf"
  // CHECK-NEXT: reussir.rc.fetch_sub(
  // CHECK: scf.if
  // CHECK-NOT: reussir.rc.dec
  // CHECK: } else {
  // CHECK: reussir.rc.inc(%[[M]] :
  // CHECK-NEXT: scf.yield
  // CHECK: return
  func.func private @box_of_borrowed_parameter(%g : !reussir.rc<!grand atomic> {reussir.borrowed = #reussir.borrowed}) -> !m {
    %gb = reussir.rc.borrow(%g : !reussir.rc<!grand atomic>) : !reussir.ref<!grand shared atomic>
    %gp = reussir.ref.project(%gb : !reussir.ref<!grand shared atomic>) [0] : !reussir.ref<!r shared atomic>
    %r = reussir.ref.load(%gp : !reussir.ref<!r shared atomic>) : !r
    reussir.rc.inc(%r : !r)
    func.call @opaque() : () -> ()
    %b = reussir.rc.borrow(%r : !r) : !reussir.ref<!root shared atomic>
    %p = reussir.ref.project(%b : !reussir.ref<!root shared atomic>) [0] : !reussir.ref<!m shared atomic>
    %m = reussir.ref.load(%p : !reussir.ref<!m shared atomic>) : !m
    reussir.rc.inc(%m : !m)
    %t = reussir.rc.dec(%r : !r) : !reussir.nullable<!reussir.token<align: 8, size: 16>>
    return %m : !m
  }

  // The box is a member of an owned parameter that the function still holds.
  // CHECK-LABEL: func.func @box_of_owned_parameter
  // CHECK: %[[M:.+]] = reussir.ref.load(%{{.+}} : !reussir.ref<!reussir.rc<!reussir.record<compound "Leaf"
  // CHECK-NEXT: reussir.rc.fetch_sub(
  // CHECK: scf.if
  // CHECK-NOT: reussir.rc.dec
  // CHECK: } else {
  // CHECK: reussir.rc.inc(%[[M]] :
  // CHECK-NEXT: scf.yield
  // CHECK: return
  func.func @box_of_owned_parameter(%g : !reussir.rc<!grand atomic>) -> !out2 {
    %gb = reussir.rc.borrow(%g : !reussir.rc<!grand atomic>) : !reussir.ref<!grand shared atomic>
    %gp = reussir.ref.project(%gb : !reussir.ref<!grand shared atomic>) [0] : !reussir.ref<!r shared atomic>
    %r = reussir.ref.load(%gp : !reussir.ref<!r shared atomic>) : !r
    reussir.rc.inc(%r : !r)
    %b = reussir.rc.borrow(%r : !r) : !reussir.ref<!root shared atomic>
    %p = reussir.ref.project(%b : !reussir.ref<!root shared atomic>) [0] : !reussir.ref<!m shared atomic>
    %m = reussir.ref.load(%p : !reussir.ref<!m shared atomic>) : !m
    reussir.rc.inc(%m : !m)
    %t = reussir.rc.dec(%r : !r) : !reussir.nullable<!reussir.token<align: 8, size: 16>>
    %v = reussir.record.compound(%g, %m : !reussir.rc<!grand atomic>, !m) : !out2
    return %v : !out2
  }

  // The call can release the owned parameter, so nothing keeps the box
  // alive. The retain stays before the release.
  // CHECK-LABEL: func.func @box_of_released_parameter
  // CHECK: %[[M:.+]] = reussir.ref.load(%{{.+}} : !reussir.ref<!reussir.rc<!reussir.record<compound "Leaf"
  // CHECK-NEXT: reussir.rc.inc(%[[M]] :
  // CHECK-NEXT: reussir.rc.fetch_sub(
  // CHECK: scf.if
  // CHECK: reussir.rc.dec(%[[M]] :
  // CHECK: } else {
  // CHECK-NOT: reussir.rc.inc
  // CHECK: return
  func.func @box_of_released_parameter(%g : !reussir.rc<!grand atomic>) -> !m {
    %gb = reussir.rc.borrow(%g : !reussir.rc<!grand atomic>) : !reussir.ref<!grand shared atomic>
    %gp = reussir.ref.project(%gb : !reussir.ref<!grand shared atomic>) [0] : !reussir.ref<!r shared atomic>
    %r = reussir.ref.load(%gp : !reussir.ref<!r shared atomic>) : !r
    reussir.rc.inc(%r : !r)
    func.call @opaque() : () -> ()
    %b = reussir.rc.borrow(%r : !r) : !reussir.ref<!root shared atomic>
    %p = reussir.ref.project(%b : !reussir.ref<!root shared atomic>) [0] : !reussir.ref<!m shared atomic>
    %m = reussir.ref.load(%p : !reussir.ref<!m shared atomic>) : !m
    reussir.rc.inc(%m : !m)
    %t = reussir.rc.dec(%r : !r) : !reussir.nullable<!reussir.token<align: 8, size: 16>>
    return %m : !m
  }

  // A member of the same type as its box is a different object than the
  // box, so the release of the box does not take one of its references.
  // CHECK-LABEL: func.func @member_of_same_type
  // CHECK: %[[M:.+]] = reussir.ref.load
  // CHECK-NEXT: reussir.rc.inc(%[[M]] :
  // CHECK-NEXT: reussir.rc.fetch_sub(
  // CHECK: scf.if
  // CHECK-NOT: reussir.rc.dec
  // CHECK: } else {
  // CHECK: reussir.rc.inc(%[[M]] :
  // CHECK-NEXT: scf.yield
  // CHECK: return
  func.func @member_of_same_type(%r : !n) -> !npair {
    %b = reussir.rc.borrow(%r : !n) : !reussir.ref<!node shared atomic>
    %p = reussir.ref.project(%b : !reussir.ref<!node shared atomic>) [1] : !reussir.ref<!n shared atomic>
    %m = reussir.ref.load(%p : !reussir.ref<!n shared atomic>) : !n
    reussir.rc.inc(%m : !n)
    reussir.rc.inc(%m : !n)
    %t = reussir.rc.dec(%r : !n) : !reussir.nullable<!reussir.token<align: 8, size: 24>>
    %v = reussir.record.compound(%m, %m : !n, !n) : !npair
    return %v : !npair
  }

  // A merge point takes the smaller number. Here both paths retain the
  // member, so the retain after the merge is the second one.
  // CHECK-LABEL: func.func @retain_on_both_paths
  // CHECK: %[[M:.+]] = reussir.ref.load
  // CHECK: scf.if %{{.+}} {
  // CHECK: {{^ +}$}}
  // CHECK-NEXT: reussir.rc.fetch_sub(
  // CHECK: scf.if
  // CHECK-NOT: reussir.rc.dec
  // CHECK: } else {
  // CHECK: reussir.rc.inc(%[[M]] :
  // CHECK-NEXT: scf.yield
  // CHECK: return
  func.func @retain_on_both_paths(%r : !r, %c : i1) -> !pair {
    %b = reussir.rc.borrow(%r : !r) : !reussir.ref<!root shared atomic>
    %p = reussir.ref.project(%b : !reussir.ref<!root shared atomic>) [0] : !reussir.ref<!m shared atomic>
    %m = reussir.ref.load(%p : !reussir.ref<!m shared atomic>) : !m
    scf.if %c {
      reussir.rc.inc(%m : !m)
    } else {
      reussir.rc.inc(%m : !m)
    }
    reussir.rc.inc(%m : !m)
    %t = reussir.rc.dec(%r : !r) : !reussir.nullable<!reussir.token<align: 8, size: 16>>
    %v = reussir.record.compound(%m, %m : !m, !m) : !pair
    return %v : !pair
  }

  // Only one path retains the member, so the number at the merge point is
  // zero. The retain stays before the release.
  // CHECK-LABEL: func.func @retain_on_one_path
  // CHECK: %[[M:.+]] = reussir.ref.load
  // CHECK: scf.if %{{.+}} {
  // CHECK: {{^ +}$}}
  // CHECK-NEXT: reussir.rc.inc(%[[M]] :
  // CHECK-NEXT: reussir.rc.fetch_sub(
  // CHECK: scf.if
  // CHECK: reussir.rc.dec(%[[M]] :
  // CHECK: } else {
  // CHECK-NOT: reussir.rc.inc
  // CHECK: return
  func.func @retain_on_one_path(%r : !r, %c : i1) -> !m {
    %b = reussir.rc.borrow(%r : !r) : !reussir.ref<!root shared atomic>
    %p = reussir.ref.project(%b : !reussir.ref<!root shared atomic>) [0] : !reussir.ref<!m shared atomic>
    %m = reussir.ref.load(%p : !reussir.ref<!m shared atomic>) : !m
    scf.if %c {
      reussir.rc.inc(%m : !m)
    }
    reussir.rc.inc(%m : !m)
    %t = reussir.rc.dec(%r : !r) : !reussir.nullable<!reussir.token<align: 8, size: 16>>
    return %m : !m
  }

  // The call between the retains can release the first reference. Both
  // retains stay before the release.
  // CHECK-LABEL: func.func @call_between_retains
  // CHECK: %[[M:.+]] = reussir.ref.load
  // CHECK-NEXT: reussir.rc.inc(%[[M]] :
  // CHECK-NEXT: call @opaque
  // CHECK-NEXT: reussir.rc.inc(%[[M]] :
  // CHECK-NEXT: reussir.rc.fetch_sub(
  // CHECK: scf.if
  // CHECK: reussir.rc.dec(%[[M]] :
  // CHECK: } else {
  // CHECK-NOT: reussir.rc.inc
  // CHECK: return
  func.func @call_between_retains(%r : !r) -> !pair {
    %b = reussir.rc.borrow(%r : !r) : !reussir.ref<!root shared atomic>
    %p = reussir.ref.project(%b : !reussir.ref<!root shared atomic>) [0] : !reussir.ref<!m shared atomic>
    %m = reussir.ref.load(%p : !reussir.ref<!m shared atomic>) : !m
    reussir.rc.inc(%m : !m)
    func.call @opaque() : () -> ()
    reussir.rc.inc(%m : !m)
    %t = reussir.rc.dec(%r : !r) : !reussir.nullable<!reussir.token<align: 8, size: 16>>
    %v = reussir.record.compound(%m, %m : !m, !m) : !pair
    return %v : !pair
  }

  // A manual retain is not a reference that the analysis counts.
  // CHECK-LABEL: func.func @manual_retain
  // CHECK: %[[M:.+]] = reussir.ref.load
  // CHECK-NEXT: reussir.rc.inc(%[[M]] : {{.+}}) {unsafe}
  // CHECK-NEXT: reussir.rc.inc(%[[M]] :
  // CHECK-NEXT: reussir.rc.fetch_sub(
  // CHECK: scf.if
  // CHECK: reussir.rc.dec(%[[M]] :
  // CHECK: } else {
  // CHECK-NOT: reussir.rc.inc
  // CHECK: return
  func.func @manual_retain(%r : !r) -> !pair {
    %b = reussir.rc.borrow(%r : !r) : !reussir.ref<!root shared atomic>
    %p = reussir.ref.project(%b : !reussir.ref<!root shared atomic>) [0] : !reussir.ref<!m shared atomic>
    %m = reussir.ref.load(%p : !reussir.ref<!m shared atomic>) : !m
    reussir.rc.inc(%m : !m) {unsafe}
    reussir.rc.inc(%m : !m)
    %t = reussir.rc.dec(%r : !r) : !reussir.nullable<!reussir.token<align: 8, size: 16>>
    %v = reussir.record.compound(%m, %m : !m, !m) : !pair
    return %v : !pair
  }

  // The retains are of two different members. Each member has one
  // reference, so both retains stay before the release.
  // CHECK-LABEL: func.func @two_members
  // CHECK: %[[A:.+]] = reussir.ref.load
  // CHECK: %[[B:.+]] = reussir.ref.load
  // CHECK-NEXT: reussir.rc.inc(%[[A]] :
  // CHECK-NEXT: reussir.rc.inc(%[[B]] :
  // CHECK-NEXT: reussir.rc.fetch_sub(
  // CHECK: scf.if
  // CHECK-DAG: reussir.rc.dec(%[[A]] :
  // CHECK-DAG: reussir.rc.dec(%[[B]] :
  // CHECK: } else {
  // CHECK-NOT: reussir.rc.inc
  // CHECK: return
  func.func @two_members(%r : !reussir.rc<!root2 atomic>) -> !pair {
    %b = reussir.rc.borrow(%r : !reussir.rc<!root2 atomic>) : !reussir.ref<!root2 shared atomic>
    %pa = reussir.ref.project(%b : !reussir.ref<!root2 shared atomic>) [0] : !reussir.ref<!m shared atomic>
    %a = reussir.ref.load(%pa : !reussir.ref<!m shared atomic>) : !m
    %pb = reussir.ref.project(%b : !reussir.ref<!root2 shared atomic>) [1] : !reussir.ref<!m shared atomic>
    %bm = reussir.ref.load(%pb : !reussir.ref<!m shared atomic>) : !m
    reussir.rc.inc(%a : !m)
    reussir.rc.inc(%bm : !m)
    %t = reussir.rc.dec(%r : !reussir.rc<!root2 atomic>) : !reussir.nullable<!reussir.token<align: 8, size: 24>>
    %v = reussir.record.compound(%a, %bm : !m, !m) : !pair
    return %v : !pair
  }

  // The call after the release can release the first reference. The second
  // retain stays after the call.
  // CHECK-LABEL: func.func @call_after_release
  // CHECK: %[[M:.+]] = reussir.ref.load
  // CHECK-NEXT: reussir.rc.inc(%[[M]] :
  // CHECK-NEXT: reussir.rc.fetch_sub(
  // CHECK: scf.if
  // CHECK: reussir.rc.dec(%[[M]] :
  // CHECK: } else {
  // CHECK-NOT: reussir.rc.inc
  // CHECK: call @opaque
  // CHECK-NEXT: reussir.rc.inc(%[[M]] :
  func.func @call_after_release(%r : !r) -> !pair {
    %b = reussir.rc.borrow(%r : !r) : !reussir.ref<!root shared atomic>
    %p = reussir.ref.project(%b : !reussir.ref<!root shared atomic>) [0] : !reussir.ref<!m shared atomic>
    %m = reussir.ref.load(%p : !reussir.ref<!m shared atomic>) : !m
    reussir.rc.inc(%m : !m)
    %t = reussir.rc.dec(%r : !r) : !reussir.nullable<!reussir.token<align: 8, size: 16>>
    func.call @opaque() : () -> ()
    reussir.rc.inc(%m : !m)
    %v = reussir.record.compound(%m, %m : !m, !m) : !pair
    return %v : !pair
  }

  // A test of the count stands between the release and the retain. The
  // retain stays after it.
  // CHECK-LABEL: func.func @count_test_after_release
  // CHECK: %[[M:.+]] = reussir.ref.load
  // CHECK: scf.if
  // CHECK: reussir.rc.dec(%[[M]] :
  // CHECK: } else {
  // CHECK-NOT: reussir.rc.inc
  // CHECK: reussir.rc.is_unique
  // CHECK-NEXT: reussir.rc.inc(%[[M]] :
  func.func @count_test_after_release(%r : !r) -> i1 {
    %b = reussir.rc.borrow(%r : !r) : !reussir.ref<!root shared atomic>
    %p = reussir.ref.project(%b : !reussir.ref<!root shared atomic>) [0] : !reussir.ref<!m shared atomic>
    %m = reussir.ref.load(%p : !reussir.ref<!m shared atomic>) : !m
    reussir.rc.inc(%m : !m)
    %t = reussir.rc.dec(%r : !r) : !reussir.nullable<!reussir.token<align: 8, size: 16>>
    %u = reussir.rc.is_unique(%m : !m) : i1
    reussir.rc.inc(%m : !m)
    return %u : i1
  }

  // A plain box keeps its code: the first retain is in the else region and
  // the second retain stays after the branch.
  // CHECK-LABEL: func.func @plain_box
  // CHECK: %[[M:.+]] = reussir.ref.load
  // CHECK-NEXT: reussir.rc.fetch(
  // CHECK: scf.if
  // CHECK-NOT: reussir.rc.dec(%[[M]]
  // CHECK: } else {
  // CHECK: reussir.rc.inc(%[[M]] :
  // CHECK-NEXT: scf.yield
  // CHECK-NEXT: } {reussir.expanded_decrement}
  // CHECK-NEXT: reussir.rc.inc(%[[M]] :
  // CHECK: return
  func.func @plain_box(%r : !reussir.rc<!plain>) -> !reussir.rc<!leaf> {
    %b = reussir.rc.borrow(%r : !reussir.rc<!plain>) : !reussir.ref<!plain shared>
    %p = reussir.ref.project(%b : !reussir.ref<!plain shared>) [0] : !reussir.ref<!reussir.rc<!leaf> shared>
    %m = reussir.ref.load(%p : !reussir.ref<!reussir.rc<!leaf> shared>) : !reussir.rc<!leaf>
    reussir.rc.inc(%m : !reussir.rc<!leaf>)
    %t = reussir.rc.dec(%r : !reussir.rc<!plain>) : !reussir.nullable<!reussir.token<align: 8, size: 16>>
    reussir.rc.inc(%m : !reussir.rc<!leaf>)
    return %m : !reussir.rc<!leaf>
  }
}
