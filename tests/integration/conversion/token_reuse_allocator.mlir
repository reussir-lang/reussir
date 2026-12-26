// RUN: %reussir-opt %s -reussir-token-reuse | %FileCheck %s %if snmalloc %{ --check-prefix=SN %} %else %{ --check-prefix=MI %}

// snmalloc gives the empty box a 16-byte block. mimalloc gives it 8 bytes.
// SN: reussir.token.realloc
// MI-NOT: reussir.token.realloc
// MI: reussir.token.alloc
// MI: reussir.token.free
!empty = !reussir.rc<!reussir.record<compound "empty" {}>>
module attributes {dlti.dl_spec = #dlti.dl_spec<#dlti.dl_entry<i64, dense<64> : vector<2xi64>>, #dlti.dl_entry<!llvm.ptr, dense<64> : vector<4xi64>>>} {
  func.func @grow(%old: !empty, %x: i64) -> !reussir.rc<i64> {
    %dead = reussir.rc.dec (%old : !empty) : !reussir.nullable<!reussir.token<align: 8, size: 8>>
    %tk = reussir.token.alloc : !reussir.token<align: 8, size: 16>
    %out = reussir.rc.create value(%x : i64) token(%tk : !reussir.token<align: 8, size: 16>) : !reussir.rc<i64>
    return %out : !reussir.rc<i64>
  }
}
