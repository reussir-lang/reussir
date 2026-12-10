// RUN: %reussir-opt %s --reussir-convert-to-std | %FileCheck %s --implicit-check-not=reussir.rc.set

// A unique view of an atomically counted array. The borrows take the atomic
// kind of the box. On the copy path a second thread can release the source
// after the uniqueness test, so the release is one `rc.fetch_sub`, and the
// last owner drops the elements and frees the box.

!elt = !reussir.rc<i64 atomic>
!arr = !reussir.array<2 x !elt>
!rc_arr = !reussir.rc<!arr atomic>

module {
  // CHECK-LABEL: func.func @update
  // CHECK: %[[UNIQUE:.+]] = reussir.rc.is_unique(%[[XS:.+]] : !reussir.rc<!reussir.array<2 x !reussir.rc<i64 atomic>> atomic>)
  // CHECK: scf.if %[[UNIQUE]]
  // CHECK: reussir.rc.borrow(%[[XS]] : {{.*}} atomic>) : !reussir.ref<!reussir.array<2 x !reussir.rc<i64 atomic>> atomic>
  // CHECK: } else {
  // CHECK: %[[SRC:.+]] = reussir.rc.borrow(%[[XS]] : {{.*}} atomic>) : !reussir.ref<!reussir.array<2 x !reussir.rc<i64 atomic>> atomic>
  // CHECK: reussir.ref.acquire(%{{.+}} : !reussir.ref<!reussir.rc<i64 atomic> atomic>)
  // CHECK: %[[PREVIOUS:.+]] = reussir.rc.fetch_sub(%[[XS]] : {{.*}} atomic>) : index
  // CHECK: %[[LAST:.+]] = arith.cmpi eq, %[[PREVIOUS]],
  // CHECK: scf.if %[[LAST]] {
  // CHECK-NEXT: reussir.ref.drop(%[[SRC]]
  // CHECK-NEXT: %[[TOKEN:.+]] = reussir.rc.reinterpret(%[[XS]]
  // CHECK-NEXT: reussir.token.free(%[[TOKEN]]
  func.func @update(%xs: !rc_arr, %x: !elt) -> !rc_arr {
    %res = reussir.array.with_unique_view (%xs : !rc_arr) -> !rc_arr {
      ^bb0(%view: memref<2x!elt>):
        %c0 = arith.constant 0 : index
        memref.store %x, %view[%c0] : memref<2x!elt>
        reussir.scf.yield
    }
    return %res : !rc_arr
  }
}
