// RUN: %reussir-opt %s -split-input-file -verify-diagnostics

// A combine limit goes to the combining lock of a flatlock cell. A mutex cell
// has no combining lock.
func.func @get_mutex(%cell: !reussir.rc<!reussir.cell<i64 mutex> atomic>,
                     %limit: i64) -> i64 {
  // expected-error @+1 {{combine_limit is only valid on a flatlock cell, got a cell of kind 'mutex'}}
  %value = reussir.cell.get(%cell : !reussir.rc<!reussir.cell<i64 mutex> atomic>) combine_limit(%limit) : i64
  return %value : i64
}

// -----

func.func @rmw_refcell(%cell: !reussir.rc<!reussir.cell<i64 exclusive>>,
                       %limit: i64) {
  // expected-error @+1 {{combine_limit is only valid on a flatlock cell, got a cell of kind 'exclusive'}}
  reussir.cell.rmw(%cell : !reussir.rc<!reussir.cell<i64 exclusive>>) combine_limit(%limit) {
    ^bb0(%current: i64):
      reussir.cell.yield(%current : i64)
  }
  return
}
