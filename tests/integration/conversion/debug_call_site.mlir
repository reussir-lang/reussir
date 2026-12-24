// RUN: %reussir-opt %s --reussir-lowering-debug-info --mlir-print-debuginfo | %reussir-translate --mlir-to-llvmir | %FileCheck %s

// Codegen can put the body of a callee in place of a call. A location in this
// body is then a call site. The callee side names the callee, and the caller
// side names the caller. `read` is not in the module, so its subprogram comes
// from the location alone.

module attributes {reussir.dbg.file_basename = "lib.rr", reussir.dbg.file_directory = "/src"} {
  // `%arg0` is the parameter `from` of both calls. The two variables share one
  // stack slot.
  // CHECK: store i64 %0, ptr %[[SLOT:[0-9]+]]
  // CHECK-NEXT: #dbg_declare(ptr %[[SLOT]], ![[FROM:[0-9]+]], !DIExpression(), ![[FROM_FIRST:[0-9]+]])
  // CHECK-NEXT: #dbg_declare(ptr %[[SLOT]], ![[FROM]], !DIExpression(), ![[FROM_SECOND:[0-9]+]])
  llvm.func @twice(%arg0: i64 loc(#param_from)) -> i64 {
    // An op that defines a variable keeps its own position.
    // CHECK: add i64 {{.*}}, !dbg ![[ADD:[0-9]+]]
    // CHECK: #dbg_declare(ptr %{{.*}}, ![[VALUE:[0-9]+]], !DIExpression(), ![[LET:[0-9]+]])
    %0 = llvm.add %arg0, %arg0 : i64 loc(#value)
    // CHECK: mul i64 {{.*}}, !dbg ![[MUL:[0-9]+]]
    %1 = llvm.mul %0, %arg0 : i64 loc(#second)
    llvm.return %1 : i64 loc(#return)
  } loc(#twice)
}

#i64 = #reussir.dbg_inttype<signed : true, i64, name : "i64">
#read_scope = #reussir.dbg_subprogram<raw_name : "read", type_params : [#i64], declaration : loc("/src/util.rr":19:1 to :30)>
#twice_scope = #reussir.dbg_subprogram<raw_name : "twice", type_params : [#i64]>
#from = #reussir.dbg_func_arg<type : #i64, name : "from", index : 1>
#local = #reussir.dbg_localvar<type : #i64, name : "value">

#twice = loc(fused<#twice_scope>["/src/lib.rr":5:1])
#return = loc("/src/lib.rr":8:5)
#call_first = loc(fused<#twice_scope>["/src/lib.rr":6:13])
#call_second = loc(fused<#twice_scope>["/src/lib.rr":7:13])
#read = loc(fused<#read_scope>["/src/util.rr":19:1])
#read_let = loc(fused<#read_scope>["/src/util.rr":20:5])
#read_add = loc(fused<#read_scope>["/src/util.rr":20:17])
#param_from = loc(fused<#from>["/src/lib.rr":5:1, "declaration"(callsite(#read at #call_first)), "declaration"(callsite(#read at #call_second))])
#value = loc(fused<#local>[callsite(#read_add at #call_first), "declaration"(callsite(#read_let at #call_first))])
#second = loc(callsite(#read_add at #call_second))

// CHECK-DAG: ![[TWICE:[0-9]+]] = distinct !DISubprogram(name: "twice", {{.*}}line: 5,
// CHECK-DAG: ![[UTIL:[0-9]+]] = !DIFile(filename: "util.rr", directory: "/src")
// CHECK-DAG: ![[READ:[0-9]+]] = distinct !DISubprogram(name: "read", {{.*}}file: ![[UTIL]], line: 19,
// CHECK-DAG: ![[FROM]] = !DILocalVariable(name: "from", arg: 1, scope: ![[READ]], file: ![[UTIL]], line: 19,
// CHECK-DAG: ![[VALUE]] = !DILocalVariable(name: "value", scope: ![[READ]], file: ![[UTIL]], line: 20,
// CHECK-DAG: ![[FIRST:[0-9]+]] = {{.*}}!DILocation(line: 6, column: 13, scope: ![[TWICE]])
// CHECK-DAG: ![[SECOND:[0-9]+]] = {{.*}}!DILocation(line: 7, column: 13, scope: ![[TWICE]])
// CHECK-DAG: ![[FROM_FIRST]] = !DILocation(line: 19, column: 1, scope: ![[READ]], inlinedAt: ![[FIRST]])
// CHECK-DAG: ![[FROM_SECOND]] = !DILocation(line: 19, column: 1, scope: ![[READ]], inlinedAt: ![[SECOND]])
// CHECK-DAG: ![[ADD]] = !DILocation(line: 20, column: 17, scope: ![[READ]], inlinedAt: ![[FIRST]])
// CHECK-DAG: ![[LET]] = !DILocation(line: 20, column: 5, scope: ![[READ]], inlinedAt: ![[FIRST]])
// CHECK-DAG: ![[MUL]] = !DILocation(line: 20, column: 17, scope: ![[READ]], inlinedAt: ![[SECOND]])
