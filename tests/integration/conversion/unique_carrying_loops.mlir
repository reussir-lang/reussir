// RUN: %reussir-opt %s --reussir-unique-carrying-recursion-analysis | %FileCheck %s
// RUN: %reussir-opt %s --reussir-unique-carrying-recursion-analysis \
// RUN:   --reussir-unique-carrying-recursion-analysis | %FileCheck %s

// Loop rules of the uniqueness-carrying analysis (see the pass source
// header). A proven state member gets `rc.assume_unique` at the start of both
// regions of its `scf.while`. A second run gives the same result.

!acc = !reussir.record<compound "Acc" {i64, i64}>
!rc = !reussir.rc<!acc>
!arc = !reussir.rc<!acc shared atomic>
!state = !reussir.record<compound [value] {i64, !acc}>
!pair = !reussir.record<compound [value] {!acc, !acc}>

module @test {
  func.func private @opaque(i64) -> !rc
  func.func private @keep(!rc)

  // A fresh initial value and a fresh value in each round.
  // CHECK-LABEL: func.func @fresh_rc_state(
  // CHECK: scf.while (%[[B:.+]] = %{{.+}})
  // CHECK-NEXT: reussir.rc.assume_unique(%[[B]] : {{.+}}) {reussir.loop_carried}
  // CHECK: } do {
  // CHECK-NEXT: ^bb0(%[[A:.+]]: !reussir.rc
  // CHECK-NEXT: reussir.rc.assume_unique(%[[A]] : {{.+}}) {reussir.loop_carried}
  func.func @fresh_rc_state(%n: i64) -> i64 {
    %c0 = arith.constant 0 : i64
    %c1 = arith.constant 1 : i64
    %r0 = reussir.record.compound(%c0, %c0 : i64, i64) : !acc
    %init = reussir.rc.create value(%r0 : !acc) : !rc
    %res = scf.while (%p = %init) : (!rc) -> !rc {
      reussir.rc.inc(%p : !rc)
      %ref = reussir.rc.borrow(%p : !rc) : !reussir.ref<!acc shared>
      %f = reussir.ref.project(%ref : !reussir.ref<!acc shared>) [0] : !reussir.ref<i64 shared>
      %v = reussir.ref.load(%f : !reussir.ref<i64 shared>) : i64
      reussir.rc.dec(%p : !rc)
      %go = arith.cmpi ult, %v, %n : i64
      scf.condition(%go) %p : !rc
    } do {
    ^bb0(%p: !rc):
      %ref = reussir.rc.borrow(%p : !rc) : !reussir.ref<!acc shared>
      %f = reussir.ref.project(%ref : !reussir.ref<!acc shared>) [0] : !reussir.ref<i64 shared>
      %v = reussir.ref.load(%f : !reussir.ref<i64 shared>) : i64
      reussir.rc.dec(%p : !rc)
      %v1 = arith.addi %v, %c1 : i64
      %r1 = reussir.record.compound(%v1, %v1 : i64, i64) : !acc
      %next = reussir.rc.create value(%r1 : !acc) : !rc
      scf.yield %next : !rc
    }
    %ref = reussir.rc.borrow(%res : !rc) : !reussir.ref<!acc shared>
    %f = reussir.ref.project(%ref : !reussir.ref<!acc shared>) [1] : !reussir.ref<i64 shared>
    %v = reussir.ref.load(%f : !reussir.ref<i64 shared>) : i64
    reussir.rc.dec(%res : !rc)
    return %v : i64
  }

  // A loop result is unique when the initial value is: the function carries
  // uniqueness. The loop also runs zero times when %n is 0.
  // CHECK-LABEL: func.func @result_carries(
  // CHECK-SAME: reussir.carrying_uniqueness
  // CHECK: reussir.rc.assume_unique
  func.func @result_carries(%n: i64) -> !rc {
    %c0 = arith.constant 0 : i64
    %r0 = reussir.record.compound(%c0, %c0 : i64, i64) : !acc
    %init = reussir.rc.create value(%r0 : !acc) : !rc
    %res = scf.while (%p = %init) : (!rc) -> !rc {
      %go = arith.cmpi ult, %c0, %n : i64
      scf.condition(%go) %p : !rc
    } do {
    ^bb0(%p: !rc):
      reussir.rc.dec(%p : !rc)
      %r1 = reussir.record.compound(%n, %n : i64, i64) : !acc
      %next = reussir.rc.create value(%r1 : !acc) : !rc
      scf.yield %next : !rc
    }
    return %res : !rc
  }

  // A member of a `[value]` state, moved out of the state in the body.
  // CHECK-LABEL: func.func @record_state(
  // CHECK: scf.while (%[[B:.+]] = %{{.+}})
  // CHECK-NEXT: %[[BE:.+]] = reussir.record.extract(%[[B]] : {{.+}}) [1]
  // CHECK-NEXT: reussir.rc.assume_unique(%[[BE]] : {{.+}}) {reussir.loop_carried}
  // CHECK: } do {
  // CHECK-NEXT: ^bb0(%[[A:.+]]: !reussir.record
  // CHECK-NEXT: %[[AE:.+]] = reussir.record.extract(%[[A]] : {{.+}}) [1]
  // CHECK-NEXT: reussir.rc.assume_unique(%[[AE]] : {{.+}}) {reussir.loop_carried}
  func.func @record_state(%n: i64) -> i64 {
    %c0 = arith.constant 0 : i64
    %c1 = arith.constant 1 : i64
    %r0 = reussir.record.compound(%c0, %c0 : i64, i64) : !acc
    %box = reussir.rc.create value(%r0 : !acc) : !rc
    %init = reussir.record.compound(%c0, %box : i64, !rc) : !state
    %res = scf.while (%s = %init) : (!state) -> !state {
      %i = reussir.record.extract(%s : !state) [0] : i64
      %b = reussir.record.extract(%s : !state) [1] : !rc
      reussir.rc.inc(%b : !rc)
      reussir.rc.dec(%b : !rc)
      %go = arith.cmpi ult, %i, %n : i64
      scf.condition(%go) %s : !state
    } do {
    ^bb0(%s: !state):
      %i = reussir.record.extract(%s : !state) [0] : i64
      %b = reussir.record.extract(%s : !state) [1] : !rc
      reussir.rc.inc(%b : !rc)
      %spill = reussir.ref.spilled(%s : !state) : !reussir.ref<!state>
      reussir.ref.drop(%spill : !reussir.ref<!state>)
      reussir.rc.dec(%b : !rc)
      %i1 = arith.addi %i, %c1 : i64
      %r1 = reussir.record.compound(%i1, %i1 : i64, i64) : !acc
      %nb = reussir.rc.create value(%r1 : !acc) : !rc
      %next = reussir.record.compound(%i1, %nb : i64, !rc) : !state
      scf.yield %next : !state
    }
    %i = reussir.record.extract(%res : !state) [0] : i64
    %spill = reussir.ref.spilled(%res : !state) : !reussir.ref<!state>
    reussir.ref.drop(%spill : !reussir.ref<!state>)
    return %i : i64
  }

  // Two members swapped in each round: each one carries the other.
  // CHECK-LABEL: func.func @swapped_members(
  // CHECK: scf.while
  // CHECK-COUNT-2: reussir.rc.assume_unique
  // CHECK: } do {
  // CHECK-COUNT-2: reussir.rc.assume_unique
  // CHECK: return
  func.func @swapped_members(%n: i64) -> i64 {
    %c0 = arith.constant 0 : i64
    %r0 = reussir.record.compound(%c0, %c0 : i64, i64) : !acc
    %x = reussir.rc.create value(%r0 : !acc) : !rc
    %r1 = reussir.record.compound(%n, %n : i64, i64) : !acc
    %y = reussir.rc.create value(%r1 : !acc) : !rc
    %init = reussir.record.compound(%x, %y : !rc, !rc) : !pair
    %res = scf.while (%s = %init) : (!pair) -> !pair {
      %go = arith.cmpi ult, %c0, %n : i64
      scf.condition(%go) %s : !pair
    } do {
    ^bb0(%s: !pair):
      %a = reussir.record.extract(%s : !pair) [0] : !rc
      reussir.rc.inc(%a : !rc)
      %b = reussir.record.extract(%s : !pair) [1] : !rc
      reussir.rc.inc(%b : !rc)
      %spill = reussir.ref.spilled(%s : !pair) : !reussir.ref<!pair>
      reussir.ref.drop(%spill : !reussir.ref<!pair>)
      %next = reussir.record.compound(%b, %a : !rc, !rc) : !pair
      scf.yield %next : !pair
    }
    %spill = reussir.ref.spilled(%res : !pair) : !reussir.ref<!pair>
    reussir.ref.drop(%spill : !reussir.ref<!pair>)
    return %c0 : i64
  }

  // The same box in two members: the initial value is shared.
  // CHECK-LABEL: func.func @same_box_twice(
  // CHECK-NOT: reussir.rc.assume_unique
  // CHECK: return
  func.func @same_box_twice(%n: i64) -> i64 {
    %c0 = arith.constant 0 : i64
    %r0 = reussir.record.compound(%c0, %c0 : i64, i64) : !acc
    %x = reussir.rc.create value(%r0 : !acc) : !rc
    reussir.rc.inc(%x : !rc)
    %init = reussir.record.compound(%x, %x : !rc, !rc) : !pair
    %res = scf.while (%s = %init) : (!pair) -> !pair {
      %go = arith.cmpi ult, %c0, %n : i64
      scf.condition(%go) %s : !pair
    } do {
    ^bb0(%s: !pair):
      scf.yield %s : !pair
    }
    %spill = reussir.ref.spilled(%res : !pair) : !reussir.ref<!pair>
    reussir.ref.drop(%spill : !reussir.ref<!pair>)
    return %c0 : i64
  }

  // One member yielded into both positions: it has two consumers.
  // CHECK-LABEL: func.func @one_box_into_two_members(
  // CHECK: scf.while
  // CHECK-NOT: reussir.rc.assume_unique
  // CHECK: return
  func.func @one_box_into_two_members(%n: i64) -> i64 {
    %c0 = arith.constant 0 : i64
    %r0 = reussir.record.compound(%c0, %c0 : i64, i64) : !acc
    %x = reussir.rc.create value(%r0 : !acc) : !rc
    %r1 = reussir.record.compound(%n, %n : i64, i64) : !acc
    %y = reussir.rc.create value(%r1 : !acc) : !rc
    %init = reussir.record.compound(%x, %y : !rc, !rc) : !pair
    %res = scf.while (%s = %init) : (!pair) -> !pair {
      %go = arith.cmpi ult, %c0, %n : i64
      scf.condition(%go) %s : !pair
    } do {
    ^bb0(%s: !pair):
      %a = reussir.record.extract(%s : !pair) [0] : !rc
      reussir.rc.inc(%a : !rc)
      reussir.rc.inc(%a : !rc)
      %spill = reussir.ref.spilled(%s : !pair) : !reussir.ref<!pair>
      reussir.ref.drop(%spill : !reussir.ref<!pair>)
      %next = reussir.record.compound(%a, %a : !rc, !rc) : !pair
      scf.yield %next : !pair
    }
    %spill = reussir.ref.spilled(%res : !pair) : !reussir.ref<!pair>
    reussir.ref.drop(%spill : !reussir.ref<!pair>)
    return %c0 : i64
  }

  // The initial value is an argument: its count is not known.
  // CHECK-LABEL: func.func @argument_init(
  // CHECK-NOT: reussir.rc.assume_unique
  // CHECK: return
  func.func @argument_init(%init: !rc, %n: i64) -> !rc {
    %c0 = arith.constant 0 : i64
    %res = scf.while (%p = %init) : (!rc) -> !rc {
      %go = arith.cmpi ult, %c0, %n : i64
      scf.condition(%go) %p : !rc
    } do {
    ^bb0(%p: !rc):
      reussir.rc.dec(%p : !rc)
      %r1 = reussir.record.compound(%n, %n : i64, i64) : !acc
      %next = reussir.rc.create value(%r1 : !acc) : !rc
      scf.yield %next : !rc
    }
    return %res : !rc
  }

  // The initial value is retained before the loop.
  // CHECK-LABEL: func.func @shared_init(
  // CHECK-NOT: reussir.rc.assume_unique
  // CHECK: return
  func.func @shared_init(%n: i64) -> !rc {
    %c0 = arith.constant 0 : i64
    %r0 = reussir.record.compound(%c0, %c0 : i64, i64) : !acc
    %init = reussir.rc.create value(%r0 : !acc) : !rc
    reussir.rc.inc(%init : !rc)
    func.call @keep(%init) : (!rc) -> ()
    %res = scf.while (%p = %init) : (!rc) -> !rc {
      %go = arith.cmpi ult, %c0, %n : i64
      scf.condition(%go) %p : !rc
    } do {
    ^bb0(%p: !rc):
      scf.yield %p : !rc
    }
    return %res : !rc
  }

  // The body stores the member elsewhere and yields it again.
  // CHECK-LABEL: func.func @stored_and_yielded(
  // CHECK-NOT: reussir.rc.assume_unique
  // CHECK: return
  func.func @stored_and_yielded(%n: i64) -> !rc {
    %c0 = arith.constant 0 : i64
    %r0 = reussir.record.compound(%c0, %c0 : i64, i64) : !acc
    %init = reussir.rc.create value(%r0 : !acc) : !rc
    %res = scf.while (%p = %init) : (!rc) -> !rc {
      %go = arith.cmpi ult, %c0, %n : i64
      scf.condition(%go) %p : !rc
    } do {
    ^bb0(%p: !rc):
      reussir.rc.inc(%p : !rc)
      func.call @keep(%p) : (!rc) -> ()
      scf.yield %p : !rc
    }
    return %res : !rc
  }

  // The body stores the member elsewhere and yields a new box: the new box
  // is unique.
  // CHECK-LABEL: func.func @stored_then_rebuilt(
  // CHECK: reussir.rc.assume_unique
  // CHECK: return
  func.func @stored_then_rebuilt(%n: i64) -> !rc {
    %c0 = arith.constant 0 : i64
    %r0 = reussir.record.compound(%c0, %c0 : i64, i64) : !acc
    %init = reussir.rc.create value(%r0 : !acc) : !rc
    %res = scf.while (%p = %init) : (!rc) -> !rc {
      %go = arith.cmpi ult, %c0, %n : i64
      scf.condition(%go) %p : !rc
    } do {
    ^bb0(%p: !rc):
      func.call @keep(%p) : (!rc) -> ()
      %r1 = reussir.record.compound(%n, %n : i64, i64) : !acc
      %next = reussir.rc.create value(%r1 : !acc) : !rc
      scf.yield %next : !rc
    }
    return %res : !rc
  }

  // The condition stores the member elsewhere.
  // CHECK-LABEL: func.func @condition_stores(
  // CHECK-NOT: reussir.rc.assume_unique
  // CHECK: return
  func.func @condition_stores(%n: i64) -> !rc {
    %c0 = arith.constant 0 : i64
    %r0 = reussir.record.compound(%c0, %c0 : i64, i64) : !acc
    %init = reussir.rc.create value(%r0 : !acc) : !rc
    %res = scf.while (%p = %init) : (!rc) -> !rc {
      reussir.rc.inc(%p : !rc)
      func.call @keep(%p) : (!rc) -> ()
      %go = arith.cmpi ult, %c0, %n : i64
      scf.condition(%go) %p : !rc
    } do {
    ^bb0(%p: !rc):
      reussir.rc.dec(%p : !rc)
      %r1 = reussir.record.compound(%n, %n : i64, i64) : !acc
      %next = reussir.rc.create value(%r1 : !acc) : !rc
      scf.yield %next : !rc
    }
    return %res : !rc
  }

  // The body yields a value loaded from a field, or an opaque call result.
  // CHECK-LABEL: func.func @loaded_or_opaque(
  // CHECK-NOT: reussir.rc.assume_unique
  // CHECK: return
  func.func @loaded_or_opaque(%n: i64, %holder: !reussir.ref<!rc>) -> !rc {
    %c0 = arith.constant 0 : i64
    %r0 = reussir.record.compound(%c0, %c0 : i64, i64) : !acc
    %init = reussir.rc.create value(%r0 : !acc) : !rc
    %res = scf.while (%p = %init) : (!rc) -> !rc {
      %go = arith.cmpi ult, %c0, %n : i64
      scf.condition(%go) %p : !rc
    } do {
    ^bb0(%p: !rc):
      reussir.rc.dec(%p : !rc)
      %odd = arith.cmpi eq, %n, %c0 : i64
      %next = scf.if %odd -> (!rc) {
        %l = reussir.ref.load(%holder : !reussir.ref<!rc>) : !rc
        reussir.rc.inc(%l : !rc)
        scf.yield %l : !rc
      } else {
        %o = func.call @opaque(%n) : (i64) -> !rc
        scf.yield %o : !rc
      }
      scf.yield %next : !rc
    }
    return %res : !rc
  }

  // A box from before the loop, consumed in every round.
  // CHECK-LABEL: func.func @outer_box_each_round(
  // CHECK-NOT: reussir.rc.assume_unique
  // CHECK: return
  func.func @outer_box_each_round(%n: i64) -> !rc {
    %c0 = arith.constant 0 : i64
    %r0 = reussir.record.compound(%c0, %c0 : i64, i64) : !acc
    %init = reussir.rc.create value(%r0 : !acc) : !rc
    %outer = reussir.rc.create value(%r0 : !acc) : !rc
    %res = scf.while (%p = %init) : (!rc) -> !rc {
      %go = arith.cmpi ult, %c0, %n : i64
      scf.condition(%go) %p : !rc
    } do {
    ^bb0(%p: !rc):
      reussir.rc.dec(%p : !rc)
      scf.yield %outer : !rc
    }
    return %res : !rc
  }

  // Nested loops: the inner loop starts from the outer member, which is
  // unique, and rebuilds it. The outer loop yields the inner result.
  // CHECK-LABEL: func.func @nested(
  // CHECK: scf.while
  // CHECK-NEXT: reussir.rc.assume_unique
  // CHECK: } do {
  // CHECK: reussir.rc.assume_unique
  // CHECK: scf.while
  // CHECK-NEXT: reussir.rc.assume_unique
  // CHECK: } do {
  // CHECK: reussir.rc.assume_unique
  func.func @nested(%n: i64) -> !rc {
    %c0 = arith.constant 0 : i64
    %r0 = reussir.record.compound(%c0, %c0 : i64, i64) : !acc
    %init = reussir.rc.create value(%r0 : !acc) : !rc
    %res = scf.while (%p = %init) : (!rc) -> !rc {
      %go = arith.cmpi ult, %c0, %n : i64
      scf.condition(%go) %p : !rc
    } do {
    ^bb0(%p: !rc):
      %inner = scf.while (%q = %p) : (!rc) -> !rc {
        %go = arith.cmpi ult, %c0, %n : i64
        scf.condition(%go) %q : !rc
      } do {
      ^bb0(%q: !rc):
        reussir.rc.dec(%q : !rc)
        %r1 = reussir.record.compound(%n, %n : i64, i64) : !acc
        %next = reussir.rc.create value(%r1 : !acc) : !rc
        scf.yield %next : !rc
      }
      scf.yield %inner : !rc
    }
    return %res : !rc
  }

  // An inner loop that yields the outer member in each of its rounds.
  // CHECK-LABEL: func.func @inner_reuses_outer(
  // CHECK: scf.while
  // CHECK-NOT: reussir.rc.assume_unique
  // CHECK: return
  func.func @inner_reuses_outer(%n: i64) -> !rc {
    %c0 = arith.constant 0 : i64
    %r0 = reussir.record.compound(%c0, %c0 : i64, i64) : !acc
    %init = reussir.rc.create value(%r0 : !acc) : !rc
    %res = scf.while (%p = %init) : (!rc) -> !rc {
      %go = arith.cmpi ult, %c0, %n : i64
      scf.condition(%go) %p : !rc
    } do {
    ^bb0(%p: !rc):
      %r1 = reussir.record.compound(%n, %n : i64, i64) : !acc
      %fresh = reussir.rc.create value(%r1 : !acc) : !rc
      %inner = scf.while (%q = %fresh) : (!rc) -> !rc {
        %go = arith.cmpi ult, %c0, %n : i64
        scf.condition(%go) %q : !rc
      } do {
      ^bb0(%q: !rc):
        reussir.rc.dec(%q : !rc)
        scf.yield %p : !rc
      }
      scf.yield %inner : !rc
    }
    return %res : !rc
  }

  // A loop in a recursive function. The self call passes a fresh box, so
  // the clone assumes the argument and proves the loop; the base function
  // does not.
  // CHECK-LABEL: func.func private @rec_loop(
  // CHECK-NOT: reussir.rc.assume_unique
  // CHECK: call @rec_loop.unique(
  func.func private @rec_loop(%l: !rc, %n: i64) -> !rc attributes {llvm.linkage = #llvm.linkage<internal>} {
    %c0 = arith.constant 0 : i64
    %c1 = arith.constant 1 : i64
    %w = scf.while (%p = %l) : (!rc) -> !rc {
      %go = arith.cmpi ult, %c0, %n : i64
      scf.condition(%go) %p : !rc
    } do {
    ^bb0(%p: !rc):
      scf.yield %p : !rc
    }
    %done = arith.cmpi eq, %n, %c0 : i64
    %r = scf.if %done -> (!rc) {
      scf.yield %w : !rc
    } else {
      reussir.rc.dec(%w : !rc)
      %r0 = reussir.record.compound(%n, %n : i64, i64) : !acc
      %fresh = reussir.rc.create value(%r0 : !acc) : !rc
      %n1 = arith.subi %n, %c1 : i64
      %rec = func.call @rec_loop(%fresh, %n1) : (!rc, i64) -> !rc
      scf.yield %rec : !rc
    }
    return %r : !rc
  }

  // An atomically counted member is proven but not asserted: LLVM does not
  // use the assumption on an acquire load. The loop result still carries the
  // fact.
  // CHECK-LABEL: func.func @atomic_state(
  // CHECK-SAME: reussir.carrying_uniqueness
  // CHECK-NOT: reussir.rc.assume_unique
  // CHECK: return
  func.func @atomic_state(%n: i64) -> !arc {
    %c0 = arith.constant 0 : i64
    %r0 = reussir.record.compound(%c0, %c0 : i64, i64) : !acc
    %init = reussir.rc.create value(%r0 : !acc) : !arc
    %res = scf.while (%p = %init) : (!arc) -> !arc {
      %go = arith.cmpi ult, %c0, %n : i64
      scf.condition(%go) %p : !arc
    } do {
    ^bb0(%p: !arc):
      reussir.rc.dec(%p : !arc)
      %r1 = reussir.record.compound(%n, %n : i64, i64) : !acc
      %next = reussir.rc.create value(%r1 : !acc) : !arc
      scf.yield %next : !arc
    }
    return %res : !arc
  }

  // The clone of @rec_loop comes last in the module.
  // CHECK-LABEL: func.func private @rec_loop.unique(
  // CHECK: reussir.rc.assume_unique(%arg0
  // CHECK: scf.while
  // CHECK-NEXT: reussir.rc.assume_unique({{.+}}) {reussir.loop_carried}
}
