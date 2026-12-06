// RUN: %reussir-opt %s -split-input-file -verify-diagnostics \
// RUN:   --reussir-emit-coverage-mapping | %FileCheck %s

// Mach-O has no comdats. The records go after the old `llvm.used` entries.

// CHECK-LABEL: llvm.func @g
// CHECK: llvm.mlir.global appending @llvm.used()
// CHECK-SAME: !llvm.array<3 x ptr>
// CHECK: llvm.mlir.addressof @g
// CHECK: llvm.mlir.addressof @[[RECORD:__covrec_[0-9A-F]+u]]
// CHECK: llvm.mlir.addressof @__llvm_coverage_mapping
// CHECK-NOT: comdat
// CHECK: llvm.mlir.global linkonce_odr hidden constant @[[RECORD]]()
// CHECK-SAME: section = "__LLVM_COV,__llvm_covfun"
// CHECK-NOT: comdat
// CHECK: section = "__LLVM_COV,__llvm_covmap"

module attributes {llvm.target_triple = "arm64-apple-macosx14.0.0"} {
  llvm.func @g() attributes {reussir.coverage.map =
      #reussir.coverage_map<name = "g", hash = 7, counters = 1, regions = [
        #reussir.coverage_region<code, 0, loc("b.rr":1:1 to 2:2)>]>} {
    llvm.return
  }
  llvm.mlir.global appending @llvm.used() {section = "llvm.metadata"} : !llvm.array<1 x ptr> {
    %0 = llvm.mlir.addressof @g : !llvm.ptr
    %1 = llvm.mlir.undef : !llvm.array<1 x ptr>
    %2 = llvm.insertvalue %0, %1[0] : !llvm.array<1 x ptr>
    llvm.return %2 : !llvm.array<1 x ptr>
  }
}

// -----

module {
  // expected-error @+2 {{a counter is not less than 'counters'}}
  func.func @h() attributes {reussir.coverage.map =
      #reussir.coverage_map<name = "h", hash = 7, counters = 1, regions = [
        #reussir.coverage_region<code, 1, loc("c.rr":1:1 to 2:2)>]>} {
    return
  }
}

// -----

// A gap region sets the high bit of its end column.

// CHECK-LABEL: func.func @gap
// CHECK: llvm.mlir.constant("\01\01\00\02\01\01\01\03\02\05\01\03\01\85\80\80\80\08")

module {
  func.func @gap() attributes {reussir.coverage.map =
      #reussir.coverage_map<name = "gap", hash = 7, counters = 2, regions = [
        #reussir.coverage_region<code, 0, loc("d.rr":1:1 to 4:2)>,
        #reussir.coverage_region<gap, 1, loc("d.rr":2:3 to 3:5)>]>} {
    return
  }
}

// -----

module {
  func.func @skipped() attributes {reussir.coverage.map =
      #reussir.coverage_map<name = "skipped", hash = 7, counters = 1, regions = [
        // expected-error @+3 {{expected ::reussir::CoverageRegionKind to be one of: code, gap}}
        // expected-error @+2 {{failed to parse Reussir_CoverageRegion parameter 'kind'}}
        // expected-error @+1 {{failed to parse Reussir_CoverageMap parameter 'regions'}}
        #reussir.coverage_region<skipped, 0, loc("e.rr":1:1 to 2:2)>]>} {
    return
  }
}

// -----

module {
  func.func @inverted() attributes {reussir.coverage.map =
      #reussir.coverage_map<name = "inverted", hash = 7, counters = 1, regions = [
        // expected-error @+2 {{a region ends before it starts}}
        // expected-error @+1 {{failed to parse Reussir_CoverageMap parameter 'regions'}}
        #reussir.coverage_region<code, 0, loc("f.rr":3:1 to 2:1)>]>} {
    return
  }
}
