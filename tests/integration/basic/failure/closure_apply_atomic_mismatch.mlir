// RUN: %reussir-opt %s --verify-diagnostics --split-input-file

module {
  func.func @apply_strips_atomic(%f: !reussir.rc<!reussir.closure<(i64) -> i64> atomic>, %x: i64) -> !reussir.rc<!reussir.closure<() -> i64>> {
    // expected-error @+1 {{result closure atomic kind must match input closure atomic kind}}
    %r = reussir.closure.apply (%x : i64) to (%f : !reussir.rc<!reussir.closure<(i64) -> i64> atomic>) : !reussir.rc<!reussir.closure<() -> i64>>
    return %r : !reussir.rc<!reussir.closure<() -> i64>>
  }
}

// -----

module {
  func.func @cursor_atomic_mismatch(%box: !reussir.ref<!reussir.closure_box<i64> atomic>) -> !reussir.ref<i8> {
    // expected-error @+1 {{cursor atomic kind must match closure box atomic kind}}
    %c = reussir.closure.cursor (%box : !reussir.ref<!reussir.closure_box<i64> atomic>) : !reussir.ref<i8> {payloadIndex = 0 : index}
    return %c : !reussir.ref<i8>
  }
}

// -----

module {
  func.func @inspect_payload_atomic_mismatch(%box: !reussir.ref<!reussir.closure_box<i64> atomic>) -> !reussir.ref<i64> {
    // expected-error @+1 {{payload reference atomic kind must match closure box atomic kind}}
    %p = reussir.closure.inspect_payload [0] (%box) : (!reussir.ref<!reussir.closure_box<i64> atomic>) -> !reussir.ref<i64>
    return %p : !reussir.ref<i64>
  }
}
