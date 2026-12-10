// RUN: %reussir-opt %s --reussir-token-instantiation --reussir-acquire-drop-expansion='outline-record=true expand-decrement=true drop-order=backward' --verify-each | %FileCheck %s --implicit-check-not=reussir.rc.inc
// RUN: %reussir-opt %s --reussir-token-instantiation --reussir-acquire-drop-expansion='outline-record=true expand-decrement=true drop-order=forward' --verify-each | %FileCheck %s --implicit-check-not=reussir.rc.inc

// An atomic closure inside a worklist-dropped recursive atomic record delegates
// directly to its vtable drop without a prior fetch_sub or a synthetic rc.inc
// on a zero count.

!closure = !reussir.rc<!reussir.closure<(i64) -> i64> atomic>
!tree_ = !reussir.record<variant "Tree" incomplete>
!leaf = !reussir.record<compound "Tree::Leaf" { !closure }>
!node = !reussir.record<compound "Tree::Node" { !tree_, !tree_ }>
!tree = !reussir.record<variant "Tree" { !leaf, !node }>
!rc_tree = !reussir.rc<!tree atomic>

module attributes { dlti.dl_spec = #dlti.dl_spec<#dlti.dl_entry<i64, dense<64> : vector<2xi64>>, #dlti.dl_entry<i32, dense<32> : vector<2xi64>>> } {
  // CHECK-LABEL: func.func private @_RNvC{{[0-9]+}}REUSSIR_DROP_release_{{.*}}(%arg0: !reussir.rc<!reussir.closure<(i64) -> i64> atomic>
  // CHECK-NEXT: reussir.rc.dec(%arg0 : !reussir.rc<!reussir.closure<(i64) -> i64> atomic>) {reussir.no_defer}
  // CHECK-NEXT: return
  func.func @drop_tree(%t: !rc_tree) {
    reussir.rc.dec(%t : !rc_tree)
    return
  }
}
