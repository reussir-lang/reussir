// REQUIRES: rcgmp
// RUN: %reussir-opt %s --reussir-token-instantiation --reussir-acquire-drop-expansion='outline-record=true expand-decrement=true' | %FileCheck %s
// RUN: %rrc %s -x mlir -t llvm-ir -Onone -o %t.ll
// RUN: %FileCheck %s --check-prefix=LLVM < %t.ll

// An array type spells the link type of its element. Below an atomic box, a
// bare array member has the array type whose elements are in their atomic
// form: a record link, a `Nullable` link, an integer handle, an array link
// with its own elements, and a closure link. The record declaration keeps
// each array as written. A scalar element does not change.

!node = !reussir.record<compound "Node" { i64 }>
!fn = !reussir.closure<(i64) -> i64>
!table = !reussir.record<compound "Table" {
  !reussir.array<2 x !reussir.rc<!node>>,
  !reussir.array<2 x !reussir.nullable<!reussir.rc<!node>>>,
  !reussir.array<2 x !rcgmp.mpz>,
  !reussir.array<2 x !reussir.rc<!reussir.array<2 x !reussir.rc<!node>>>>,
  !reussir.array<2 x !reussir.rc<!fn>>,
  !reussir.array<2 x i64>,
  !reussir.array<? x !reussir.rc<!node>>
}>
!arc = !reussir.rc<!table atomic>
!ref = !reussir.ref<!table shared atomic>
!anode = !reussir.rc<!node atomic>
!nodes = !reussir.array<2 x !anode>
!nested = !reussir.array<2 x !reussir.rc<!nodes atomic>>
!ints = !reussir.array<2 x !rcgmp.mpz<atomic>>

module {
  // CHECK-LABEL: func.func private @_RINvNvC4core9intrinsic20drop_in_place_atomicTableE(
  // CHECK: reussir.ref.project({{.*}}) [0] : !reussir.ref<!reussir.rc<!reussir.array<2 x !reussir.rc<!reussir.record<compound "Node" {i64}> atomic>> atomic> atomic>
  // CHECK: reussir.rc.fetch_sub(%{{[0-9a-z]+}} : !reussir.rc<!reussir.record<compound "Node" {i64}> atomic>)
  // CHECK: reussir.ref.project({{.*}}) [1] : !reussir.ref<!reussir.rc<!reussir.array<2 x !reussir.nullable<!reussir.rc<!reussir.record<compound "Node" {i64}> atomic>>> atomic> atomic>
  // CHECK: reussir.rc.fetch_sub(%{{[0-9a-z]+}} : !reussir.rc<!reussir.record<compound "Node" {i64}> atomic>)
  // CHECK: reussir.ref.project({{.*}}) [2] : !reussir.ref<!reussir.rc<!reussir.array<2 x !rcgmp.mpz<atomic>> atomic> atomic>
  // CHECK: rcgmp.release %{{[0-9a-z]+}} : <atomic>
  // CHECK: reussir.ref.project({{.*}}) [3] : !reussir.ref<!reussir.rc<!reussir.array<2 x !reussir.rc<!reussir.array<2 x !reussir.rc<!reussir.record<compound "Node" {i64}> atomic>> atomic>> atomic> atomic>
  // CHECK: reussir.rc.fetch_sub(%{{[0-9a-z]+}} : !reussir.rc<!reussir.array<2 x !reussir.rc<!reussir.record<compound "Node" {i64}> atomic>> atomic>)
  // CHECK: reussir.rc.fetch_sub(%{{[0-9a-z]+}} : !reussir.rc<!reussir.record<compound "Node" {i64}> atomic>)
  // CHECK: reussir.ref.project({{.*}}) [4] : !reussir.ref<!reussir.rc<!reussir.array<2 x !reussir.rc<!reussir.closure<(i64) -> i64> atomic>> atomic> atomic>
  // CHECK: reussir.rc.dec(%{{[0-9a-z]+}} : !reussir.rc<!reussir.closure<(i64) -> i64> atomic>)
  // CHECK: reussir.ref.project({{.*}}) [5] : !reussir.ref<!reussir.rc<!reussir.array<2 x i64> atomic> atomic>
  // CHECK: reussir.ref.project({{.*}}) [6] : !reussir.ref<!reussir.rc<!reussir.array<? x !reussir.rc<!reussir.record<compound "Node" {i64}> atomic>> atomic> atomic>
  // CHECK: scf.for
  // CHECK: reussir.rc.fetch_sub(%{{[0-9a-z]+}} : !reussir.rc<!reussir.record<compound "Node" {i64}> atomic>)

  // The drop has no count operation that is not atomic.
  // LLVM-LABEL: define void @drop(
  // LLVM-NOT: store i32
  // LLVM: atomicrmw sub ptr %{{[0-9]+}}, i64 1 release
  // LLVM-NOT: store i32
  func.func @drop(%t : !arc) {
    reussir.rc.dec(%t : !arc)
    return
  }

  // The view of the member has the atomic element type, and a loaded element
  // is an atomic link.
  // CHECK-LABEL: func.func @read_record
  // CHECK: reussir.array.view({{.*}}) : memref<2x!reussir.rc<!reussir.record<compound "Node" {i64}> atomic>>
  // CHECK: reussir.rc.inc(%{{[0-9a-z]+}} : !reussir.rc<!reussir.record<compound "Node" {i64}> atomic>)
  // LLVM-LABEL: define ptr @read_record(
  // LLVM: atomicrmw add ptr %{{[0-9]+}}, i32 1 monotonic
  func.func @read_record(%t : !arc, %i : index) -> !anode {
    %r = reussir.rc.borrow(%t : !arc) : !ref
    %p = reussir.ref.project(%r : !ref) [0] : !reussir.ref<!reussir.rc<!nodes atomic> shared atomic>
    %a = reussir.ref.load(%p : !reussir.ref<!reussir.rc<!nodes atomic> shared atomic>) : !reussir.rc<!nodes atomic>
    %b = reussir.rc.borrow(%a : !reussir.rc<!nodes atomic>) : !reussir.ref<!nodes shared atomic>
    %v = reussir.array.view(%b : !reussir.ref<!nodes shared atomic>) : memref<2 x !anode>
    %e = memref.load %v[%i] : memref<2 x !anode>
    reussir.rc.inc(%e : !anode)
    return %e : !anode
  }

  // CHECK-LABEL: func.func @read_nested
  // CHECK: reussir.rc.inc(%{{[0-9a-z]+}} : !reussir.rc<!reussir.record<compound "Node" {i64}> atomic>)
  func.func @read_nested(%t : !arc, %i : index) -> !anode {
    %r = reussir.rc.borrow(%t : !arc) : !ref
    %p = reussir.ref.project(%r : !ref) [3] : !reussir.ref<!reussir.rc<!nested atomic> shared atomic>
    %a = reussir.ref.load(%p : !reussir.ref<!reussir.rc<!nested atomic> shared atomic>) : !reussir.rc<!nested atomic>
    %b = reussir.rc.borrow(%a : !reussir.rc<!nested atomic>) : !reussir.ref<!nested shared atomic>
    %v = reussir.array.view(%b : !reussir.ref<!nested shared atomic>) : memref<2 x !reussir.rc<!nodes atomic>>
    %row = memref.load %v[%i] : memref<2 x !reussir.rc<!nodes atomic>>
    %rb = reussir.rc.borrow(%row : !reussir.rc<!nodes atomic>) : !reussir.ref<!nodes shared atomic>
    %rv = reussir.array.view(%rb : !reussir.ref<!nodes shared atomic>) : memref<2 x !anode>
    %e = memref.load %rv[%i] : memref<2 x !anode>
    reussir.rc.inc(%e : !anode)
    return %e : !anode
  }

  // CHECK-LABEL: func.func @read_integer
  // CHECK: rcgmp.retain %{{[0-9a-z]+}} : <atomic>
  // LLVM-LABEL: define ptr @read_integer(
  // LLVM: atomicrmw add ptr %{{[0-9]+}}, i64 1 monotonic
  func.func @read_integer(%t : !arc, %i : index) -> !rcgmp.mpz<atomic> {
    %r = reussir.rc.borrow(%t : !arc) : !ref
    %p = reussir.ref.project(%r : !ref) [2] : !reussir.ref<!reussir.rc<!ints atomic> shared atomic>
    %a = reussir.ref.load(%p : !reussir.ref<!reussir.rc<!ints atomic> shared atomic>) : !reussir.rc<!ints atomic>
    %b = reussir.rc.borrow(%a : !reussir.rc<!ints atomic>) : !reussir.ref<!ints shared atomic>
    %v = reussir.array.view(%b : !reussir.ref<!ints shared atomic>) : memref<2 x !rcgmp.mpz<atomic>>
    %e = memref.load %v[%i] : memref<2 x !rcgmp.mpz<atomic>>
    rcgmp.retain %e : !rcgmp.mpz<atomic>
    return %e : !rcgmp.mpz<atomic>
  }
}
