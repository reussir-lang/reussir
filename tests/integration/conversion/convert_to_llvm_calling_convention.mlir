// RUN: %reussir-opt %s --reussir-convert-to-llvm | %FileCheck %s --implicit-check-not=llvm.CConv
// RUN: %reussir-opt %s --reussir-lowering-basic-ops --reussir-convert-to-llvm | %FileCheck %s --implicit-check-not=llvm.CConv
// RUN: sed 's/x86_64-pc-linux-gnu/x86_64-apple-darwin/' %s | %reussir-opt - --reussir-convert-to-llvm | %FileCheck %s --implicit-check-not=llvm.CConv

// LLVM does not compile `preserve_most` correctly for these targets.
// RUN: sed 's/x86_64-pc-linux-gnu/x86_64-pc-windows-msvc/' %s | %reussir-opt - --reussir-convert-to-llvm | %FileCheck %s --check-prefix=UNSPECIFIED --implicit-check-not=llvm.CConv --implicit-check-not=preserve_mostcc
// RUN: sed 's/x86_64-pc-linux-gnu/aarch64-unknown-linux-gnu/' %s | %reussir-opt - --reussir-lowering-basic-ops --reussir-convert-to-llvm | %FileCheck %s --check-prefix=UNSPECIFIED --implicit-check-not=llvm.CConv --implicit-check-not=preserve_mostcc
// RUN: sed 's/x86_64-pc-linux-gnu/riscv64-unknown-linux-gnu/' %s | %reussir-opt - --reussir-convert-to-llvm | %FileCheck %s --check-prefix=UNSPECIFIED --implicit-check-not=llvm.CConv --implicit-check-not=preserve_mostcc
// RUN: sed 's/x86_64-pc-linux-gnu/i686-unknown-linux-gnu/' %s | %reussir-opt - --reussir-convert-to-llvm | %FileCheck %s --check-prefix=UNSPECIFIED --implicit-check-not=llvm.CConv --implicit-check-not=preserve_mostcc

// `llvm.CConv` gives a convention to a function. Each direct call gets the
// convention of its callee, also in a trampoline. On a target that does not
// support the convention, the function and the calls do not specify one.
module attributes {llvm.target_triple = "x86_64-pc-linux-gnu"} {
  func.func @user(%x: i64) -> i64 {
    %a = func.call @before(%x) : (i64) -> i64
    %b = func.call @after(%a) : (i64) -> i64
    %c = func.call @imported(%b) : (i64) -> i64
    return %c : i64
  }
  func.func private @before(i64) -> i64 attributes {llvm.cold, llvm.CConv = #llvm.cconv<preserve_mostcc>}
  func.func @after(%x: i64) -> i64 attributes {llvm.cold, llvm.CConv = #llvm.cconv<preserve_mostcc>} {
    %r = func.call @user(%x) : (i64) -> i64
    return %r : i64
  }
  func.func private @imported(i64) -> i64 attributes {llvm.cold, llvm.CConv = #llvm.cconv<preserve_mostcc>}

  reussir.trampoline export "C" @after_c = @after
  reussir.trampoline import "C" @imported_c = @imported
}

// CHECK-LABEL: llvm.func @user(
// CHECK: llvm.call preserve_mostcc @before(
// CHECK: llvm.call preserve_mostcc @after(
// CHECK: llvm.call preserve_mostcc @imported(
// CHECK: llvm.func preserve_mostcc @before(i64) -> i64 attributes {cold
// CHECK-LABEL: llvm.func preserve_mostcc @after(
// CHECK-SAME: attributes {cold
// CHECK: llvm.call @user(
// CHECK-LABEL: llvm.func @after_c(
// CHECK: llvm.call preserve_mostcc @after(
// CHECK-LABEL: llvm.func preserve_mostcc @imported(
// CHECK-SAME: attributes {cold
// CHECK: llvm.call @imported_c(

// UNSPECIFIED-LABEL: llvm.func @user(
// UNSPECIFIED: llvm.call @before(
// UNSPECIFIED: llvm.call @after(
// UNSPECIFIED: llvm.call @imported(
// UNSPECIFIED: llvm.func @before(i64) -> i64 attributes {cold
// UNSPECIFIED-LABEL: llvm.func @after(
// UNSPECIFIED-SAME: attributes {cold
// UNSPECIFIED-LABEL: llvm.func @after_c(
// UNSPECIFIED: llvm.call @after(
// UNSPECIFIED-LABEL: llvm.func @imported(
// UNSPECIFIED-SAME: attributes {cold
// UNSPECIFIED: llvm.call @imported_c(
