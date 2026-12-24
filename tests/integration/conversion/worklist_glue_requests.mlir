// REQUIRES: linux
// A drop site asks for the worklist glue of its type. The glue's name is a
// hash of its printed signature, so naming it at every request costs the
// number of requests times the length of the signature. The inputs are
// generated (Inputs/worklist_glue_requests.py); this file only drives them.

// Three drops of one record share one entry function.
// RUN: %python %S/Inputs/worklist_glue_requests.py %t.small.mlir 3 8
// RUN: %reussir-opt %t.small.mlir --reussir-acquire-drop-expansion='outline-record=true expand-decrement=true' --verify-each -o %t.once.mlir
// RUN: %FileCheck %s --input-file=%t.once.mlir --implicit-check-not='func.func private @_RNvC{{[0-9]+}}REUSSIR_DROP_entry_backward'
// CHECK-COUNT-1: func.func private @_RNvC{{[0-9]+}}REUSSIR_DROP_entry_backward
// CHECK-COUNT-3: call @_RNvC{{[0-9]+}}REUSSIR_DROP_entry_backward

// A new drop in that output finds the glue of the earlier run by its name.
// RUN: %python %S/Inputs/worklist_glue_requests.py %t.more.mlir 1 8 %t.once.mlir
// RUN: %reussir-opt %t.more.mlir --reussir-acquire-drop-expansion='outline-record=true expand-decrement=true' --verify-each \
// RUN:   | %FileCheck %s --check-prefix=AGAIN --implicit-check-not='func.func private @_RNvC{{[0-9]+}}REUSSIR_DROP_entry_backward'
// AGAIN-COUNT-1: func.func private @_RNvC{{[0-9]+}}REUSSIR_DROP_entry_backward
// AGAIN-COUNT-4: call @_RNvC{{[0-9]+}}REUSSIR_DROP_entry_backward

// 5000 drops of a record whose name has 1000000 characters. Naming the glue
// at each of them takes about a minute of processor time; the limit is 10 s.
// RUN: %python %S/Inputs/worklist_glue_requests.py %t.mlir 5000 1000000
// RUN: bash -c 'ulimit -t 10 && exec %reussir-opt %t.mlir --reussir-acquire-drop-expansion="outline-record=true expand-decrement=true" --emit-bytecode -o %t.bc'
