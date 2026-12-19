// REQUIRES: rcgmp
// RUN: %reussir-opt %s --reussir-token-instantiation --reussir-acquire-drop-expansion='outline-record=true expand-decrement=true' | %FileCheck %s
// RUN: %rrc %s -x mlir -t llvm-ir -Onone -o %t.ll
// RUN: %FileCheck %s --check-prefix=LLVM < %t.ll

// An atomic box gives its kind to each member that the record declares bare:
// a record of a different definition, a `Nullable` link, an integer handle, an
// array box, a closure box and the link in a `[value]` record. No member is in
// the recursive group of `Config`. An explicit atomic link and a cell box keep
// their written types.

!label = !reussir.record<compound "Label" { i64 }>
!pair = !reussir.record<compound "Pair" [value] { !label, i64 }>
!config = !reussir.record<compound "Config" {
  !label,
  !reussir.nullable<!reussir.rc<!label>>,
  !rcgmp.mpz,
  !reussir.array<4 x i64>,
  !reussir.closure<(i64) -> i64>,
  !pair,
  !reussir.rc<!label atomic>,
  !reussir.cell<i64 atomic>
}>
!arc = !reussir.rc<!config atomic>
!ref = !reussir.ref<!config shared atomic>

module {
  // CHECK-LABEL: func.func private @_RINvNvC4core9intrinsic20drop_in_place_atomicPairE(
  // CHECK: reussir.rc.fetch_sub(%{{[0-9a-z]+}} : !reussir.rc<!reussir.record<compound "Label" {i64}> atomic>)

  // CHECK-LABEL: func.func private @_RINvNvC4core9intrinsic20drop_in_place_atomicConfigE(
  // CHECK: reussir.ref.project({{.*}}) [0] : !reussir.ref<!reussir.rc<!reussir.record<compound "Label" {i64}> atomic> atomic>
  // CHECK: reussir.rc.fetch_sub(%{{[0-9a-z]+}} : !reussir.rc<!reussir.record<compound "Label" {i64}> atomic>)
  // CHECK: reussir.ref.project({{.*}}) [1] : !reussir.ref<!reussir.nullable<!reussir.rc<!reussir.record<compound "Label" {i64}> atomic>> atomic>
  // CHECK: reussir.rc.fetch_sub(%{{[0-9a-z]+}} : !reussir.rc<!reussir.record<compound "Label" {i64}> atomic>)
  // CHECK: reussir.ref.project({{.*}}) [2] : !reussir.ref<!rcgmp.mpz<atomic> atomic>
  // CHECK: rcgmp.release %{{[0-9a-z]+}} : <atomic>
  // CHECK: reussir.rc.fetch_sub(%{{[0-9a-z]+}} : !reussir.rc<!reussir.array<4 x i64> atomic>)
  // CHECK: reussir.rc.dec(%{{[0-9a-z]+}} : !reussir.rc<!reussir.closure<(i64) -> i64> atomic>)
  // CHECK: call @_RINvNvC4core9intrinsic20drop_in_place_atomicPairE(
  // CHECK: reussir.rc.fetch_sub(%{{[0-9a-z]+}} : !reussir.rc<!reussir.record<compound "Label" {i64}> atomic>)
  // CHECK: reussir.rc.fetch_sub(%{{[0-9a-z]+}} : !reussir.rc<!reussir.cell<i64 atomic> atomic>)

  // The drop has no count operation that is not atomic.
  // LLVM-LABEL: define void @drop(
  // LLVM-NOT: store i32
  // LLVM: atomicrmw sub ptr %{{[0-9]+}}, i64 1 release
  // LLVM-NOT: store i32
  func.func @drop(%c : !arc) {
    reussir.rc.dec(%c : !arc)
    return
  }

  // A read through the atomic box gives the atomic form of the handle.
  // CHECK-LABEL: func.func @read_integer
  // CHECK: rcgmp.retain %{{[0-9a-z]+}} : <atomic>
  // LLVM-LABEL: define ptr @read_integer(
  // LLVM: atomicrmw add ptr %{{[0-9]+}}, i64 1 monotonic
  func.func @read_integer(%c : !arc) -> !rcgmp.mpz<atomic> {
    %r = reussir.rc.borrow(%c : !arc) : !ref
    %p = reussir.ref.project(%r : !ref) [2] : !reussir.ref<!rcgmp.mpz<atomic> shared atomic>
    %v = reussir.ref.load(%p : !reussir.ref<!rcgmp.mpz<atomic> shared atomic>) : !rcgmp.mpz<atomic>
    rcgmp.retain %v : !rcgmp.mpz<atomic>
    return %v : !rcgmp.mpz<atomic>
  }

  // The link in a `[value]` record has the atomic kind through the reference.
  // CHECK-LABEL: func.func @read_pair_link
  // CHECK: reussir.rc.inc(%{{[0-9a-z]+}} : !reussir.rc<!reussir.record<compound "Label" {i64}> atomic>)
  func.func @read_pair_link(%c : !arc) -> !reussir.rc<!label atomic> {
    %r = reussir.rc.borrow(%c : !arc) : !ref
    %p = reussir.ref.project(%r : !ref) [5] : !reussir.ref<!pair shared atomic>
    %lp = reussir.ref.project(%p : !reussir.ref<!pair shared atomic>) [0] : !reussir.ref<!reussir.rc<!label atomic> shared atomic>
    %l = reussir.ref.load(%lp : !reussir.ref<!reussir.rc<!label atomic> shared atomic>) : !reussir.rc<!label atomic>
    reussir.rc.inc(%l : !reussir.rc<!label atomic>)
    return %l : !reussir.rc<!label atomic>
  }
}
