// RUN: %reussir-opt %s --reussir-convert-to-std | %FileCheck %s --check-prefix=STD --implicit-check-not=reussir.rc.set
// RUN: %reussir-opt %s --reussir-convert-to-std --reussir-acquire-drop-expansion='expand-decrement=true outline-record=true' --reussir-token-reuse | %FileCheck %s --check-prefix=FULL --implicit-check-not=reussir.rc.set

// A unique view of an atomically counted array. The borrows take the atomic
// kind of the box. On the copy path a second thread can release the source
// after the uniqueness test, so ConvertToSTD emits `rc.dec`, which
// AcquireDropExpansion and TokenReuse expand into `rc.fetch_sub`, element
// drops, and a sunk `token.free`. A freshly created single-use atomic array
// folds directly in place with no uniqueness check.

!elt = !reussir.rc<i64 atomic>
!arr = !reussir.array<2 x !elt>
!rc_arr = !reussir.rc<!arr atomic>

module attributes { dlti.dl_spec = #dlti.dl_spec<#dlti.dl_entry<i64, dense<64> : vector<2xi64>>, #dlti.dl_entry<i32, dense<32> : vector<2xi64>>> } {
  // STD-LABEL: func.func @update
  // STD: %[[UNIQUE:.+]] = reussir.rc.is_unique(%[[XS:.+]] : !reussir.rc<!reussir.array<2 x !reussir.rc<i64 atomic>> atomic>)
  // STD: scf.if %[[UNIQUE]]
  // STD: reussir.rc.borrow(%[[XS]] : {{.*}} atomic>) : !reussir.ref<!reussir.array<2 x !reussir.rc<i64 atomic>> atomic>
  // STD: } else {
  // STD: reussir.rc.borrow(%[[XS]] : {{.*}} atomic>) : !reussir.ref<!reussir.array<2 x !reussir.rc<i64 atomic>> atomic>
  // STD: reussir.ref.acquire(%{{.+}} : !reussir.ref<!reussir.rc<i64 atomic> atomic>)
  // STD: reussir.rc.dec(%[[XS]] : !reussir.rc<!reussir.array<2 x !reussir.rc<i64 atomic>> atomic>) : !reussir.nullable<!reussir.token<align : 8, size : 24>>
  //
  // FULL-LABEL: func.func @update
  // FULL: %[[UNIQUE:.+]] = reussir.rc.is_unique(%[[XS:.+]] : !reussir.rc<!reussir.array<2 x !reussir.rc<i64 atomic>> atomic>)
  // FULL: scf.if %[[UNIQUE]]
  // FULL: } else {
  // FULL: %[[PREVIOUS:.+]] = reussir.rc.fetch_sub(%[[XS]] : {{.*}} atomic>) : index
  // FULL: %[[LAST:.+]] = arith.cmpi eq, %[[PREVIOUS]],
  // FULL: scf.if %{{.+}} ->
  // FULL: reussir.rc.fetch_sub(%{{.+}} : !reussir.rc<i64 atomic>)
  // FULL: %[[TOKEN:.+]] = reussir.rc.reinterpret(%[[XS]]
  // FULL: reussir.token.free(%[[TOKEN]]
  func.func @update(%xs: !rc_arr, %x: !elt) -> !rc_arr {
    %res = reussir.array.with_unique_view (%xs : !rc_arr) -> !rc_arr {
      ^bb0(%view: memref<2x!elt>):
        %c0 = arith.constant 0 : index
        memref.store %x, %view[%c0] : memref<2x!elt>
        reussir.scf.yield
    }
    return %res : !rc_arr
  }

  // STD-LABEL: func.func @fresh_in_place
  // STD-NOT: reussir.rc.is_unique
  // STD-NOT: reussir.rc.dec
  // STD: reussir.rc.borrow(%{{.+}} : !reussir.rc<!reussir.array<2 x !reussir.rc<i64 atomic>> atomic>)
  // STD: memref.store
  func.func @fresh_in_place(%tok: !reussir.token<align: 8, size: 24>, %x: !elt) -> !rc_arr {
    %xs = reussir.array.create extents() token(%tok : !reussir.token<align: 8, size: 24>) : !rc_arr
    %res = reussir.array.with_unique_view (%xs : !rc_arr) -> !rc_arr {
      ^bb0(%view: memref<2x!elt>):
        %c0 = arith.constant 0 : index
        memref.store %x, %view[%c0] : memref<2x!elt>
        reussir.scf.yield
    }
    return %res : !rc_arr
  }
}
