// RUN: %reussir-opt %s --reussir-lowering-debug-info --mlir-print-debuginfo | %reussir-translate --mlir-to-llvmir | %FileCheck %s

// The body of `read` replaces a call in each function here. The variables of
// `read` must stay in the debug info.

module attributes {reussir.dbg.file_basename = "lib.rr", reussir.dbg.file_directory = "/src"} {
  llvm.func @next(i64) -> i64

  // `read` does not use its parameter `from`.
  // CHECK-LABEL: define i64 @unused(
  // CHECK: store i64 %0, ptr %[[UNUSED:[0-9]+]]
  // CHECK-NEXT: #dbg_declare(ptr %[[UNUSED]], ![[FROM:[0-9]+]],
  llvm.func @unused(%arg0: i64 loc(#param_from)) -> i64 {
    %0 = llvm.mlir.constant(1 : i64) : i64 loc(#return)
    llvm.return %0 : i64 loc(#return)
  } loc(#caller)

  // The inliner copied `caller` into `outer`. The slot of the variable has no
  // source line.
  // CHECK-LABEL: define i64 @outer(
  // CHECK: alloca i64, align 8, !dbg ![[PROLOGUE:[0-9]+]]
  // CHECK: add i64 {{.*}}, !dbg ![[ADD:[0-9]+]]
  // CHECK: #dbg_declare(ptr %{{.*}}, ![[VALUE:[0-9]+]], !DIExpression(), ![[NESTED:[0-9]+]])
  llvm.func @outer(%arg0: i64) -> i64 {
    %0 = llvm.add %arg0, %arg0 : i64 loc(#copied_value)
    llvm.return %0 : i64 loc(#return)
  } loc(#outer)

  // The variable `value` of `read` has the same position as its value. The
  // caller gives the value to its own variable `value`.
  // CHECK-LABEL: define i64 @same(
  // CHECK: #dbg_declare(ptr %[[SAME:[0-9]+]], !{{[0-9]+}}, !DIExpression(), ![[LET:[0-9]+]])
  // CHECK-NEXT: #dbg_declare(ptr %[[SAME]], !{{[0-9]+}}, !DIExpression(), ![[CALLER_LET:[0-9]+]])
  llvm.func @same(%arg0: i64) -> i64 {
    %0 = llvm.add %arg0, %arg0 : i64 loc(#same_position)
    llvm.return %0 : i64 loc(#return)
  } loc(#caller)

  // Synthetic code has no source position. LLVM needs a location on each call,
  // and on the caller side of the code of a callee.
  // CHECK-LABEL: define i64 @synthetic(
  // CHECK: call i64 @next({{.*}}), !dbg ![[LINE_ZERO:[0-9]+]]
  // CHECK: call i64 @next({{.*}}), !dbg ![[IN_READ:[0-9]+]]
  llvm.func @synthetic(%arg0: i64) -> i64 {
    %0 = llvm.call @next(%arg0) : (i64) -> i64 loc(#synthetic_let)
    %1 = llvm.call @next(%0) : (i64) -> i64 loc(#synthetic_call)
    llvm.return %1 : i64 loc(#return)
  } loc(#synthetic)
}

#i64 = #reussir.dbg_inttype<signed : true, i64, name : "i64">
#read_scope = #reussir.dbg_subprogram<raw_name : "read", type_params : [#i64], declaration : loc("/src/util.rr":19:1 to :30)>
#caller_scope = #reussir.dbg_subprogram<raw_name : "caller", type_params : [#i64], declaration : loc("/src/lib.rr":5:1)>
#outer_scope = #reussir.dbg_subprogram<raw_name : "outer", type_params : [#i64]>
#synthetic_scope = #reussir.dbg_subprogram<raw_name : "synthetic", type_params : [#i64]>
#from = #reussir.dbg_func_arg<type : #i64, name : "from", index : 1>
#local = #reussir.dbg_localvar<type : #i64, name : "value">

#caller = loc(fused<#caller_scope>["/src/lib.rr":5:1])
#outer = loc(fused<#outer_scope>["/src/lib.rr":11:1])
#synthetic = loc(fused<#synthetic_scope>["/src/lib.rr":21:1])
#return = loc("/src/lib.rr":8:5)
#call = loc(fused<#caller_scope>["/src/lib.rr":6:13])
#read = loc(fused<#read_scope>["/src/util.rr":19:1])
#read_let = loc(fused<#read_scope>["/src/util.rr":20:5])
#read_add = loc(fused<#read_scope>["/src/util.rr":20:17])
#param_from = loc(fused<#from>["/src/lib.rr":5:1, "declaration"(callsite(#read at #call))])
#value = loc(fused<#local>[callsite(#read_add at #call), "declaration"(callsite(#read_let at #call))])
#copied_value = loc(callsite(#value at "/src/lib.rr":12:5))
#same_position = loc(fused<#local>[callsite(#read_let at #call), "declaration"(callsite(#read_let at #call)), "declaration"("/src/lib.rr":6:5)])
#synthetic_let = loc(fused<#local>["declaration"("/src/lib.rr":6:5)])
#synthetic_call = loc(callsite(#read_add at fused<#synthetic_scope>[unknown]))

// CHECK-DAG: ![[READ:[0-9]+]] = distinct !DISubprogram(name: "read",
// CHECK-DAG: ![[OUTER:[0-9]+]] = distinct !DISubprogram(name: "outer",
// CHECK-DAG: ![[SYNTHETIC:[0-9]+]] = distinct !DISubprogram(name: "synthetic",
// CHECK-DAG: ![[FROM]] = !DILocalVariable(name: "from", arg: 1, scope: ![[READ]],
// CHECK-DAG: ![[VALUE]] = !DILocalVariable(name: "value", scope: ![[READ]],
// CHECK-DAG: ![[PROLOGUE]] = !DILocation(line: 0, scope: ![[OUTER]])
// CHECK-DAG: ![[OUTER_CALL:[0-9]+]] = {{.*}}!DILocation(line: 12, column: 5, scope: ![[OUTER]])
// CHECK-DAG: ![[CALL:[0-9]+]] = {{.*}}!DILocation(line: 6, column: 13, scope: !{{[0-9]+}}, inlinedAt: ![[OUTER_CALL]])
// CHECK-DAG: ![[ADD]] = !DILocation(line: 20, column: 17, scope: ![[READ]], inlinedAt: ![[CALL]])
// CHECK-DAG: ![[NESTED]] = !DILocation(line: 20, column: 5, scope: ![[READ]], inlinedAt: ![[CALL]])
// CHECK-DAG: ![[LET]] = !DILocation(line: 20, column: 5, scope: ![[READ]], inlinedAt: !{{[0-9]+}})
// CHECK-DAG: ![[CALLER_LET]] = !DILocation(line: 6, column: 5, scope: !{{[0-9]+}})
// CHECK-DAG: ![[LINE_ZERO]] = !DILocation(line: 0, scope: ![[SYNTHETIC]])
// CHECK-DAG: ![[IN_READ]] = !DILocation(line: 20, column: 17, scope: ![[READ]], inlinedAt: ![[LINE_ZERO]])
