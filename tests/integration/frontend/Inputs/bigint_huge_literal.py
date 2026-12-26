#!/usr/bin/env python3
"""bigint_huge_literal.py OUT.rr: write a program with 50000-digit literals.

`p` is 3^104795. The program contains `p` as a `Nat` literal, `-p` as an `Int`
literal, and `p` and `p + 1` as match keys. It compares them with the result of
`ipowi`.
"""
import sys

if hasattr(sys, "set_int_max_str_digits"):
    sys.set_int_max_str_digits(0)

k = 104795
p = 3**k
digits = str(p)
assert len(digits) == 50000
lines = [
    "fn nat(x : u64) -> Nat { x as Nat }",
    f"fn nat_literal() -> Nat {{ let k : Nat = {digits}; k }}",
    f"fn int_literal() -> Int {{ let k : Int = -{digits}; k }}",
    "fn keyed(n : Nat) -> i64 {",
    "    match n {",
    f"        {digits} => 1,",
    f"        {p + 1} => 2,",
    "        _ => 0",
    "    }",
    "}",
    "fn digit(ok : bool) -> i64 { if ok { 1 } else { 0 } }",
    "pub fn main(three : u64) -> i64 {",
    f"    let p = core::intrinsic::bigint::ipowi(nat(three), {k});",
    "    digit(nat_literal() == p) + digit(int_literal() == int_zero() - (p as Int)) * 10",
    "        + digit(keyed(p) == 1 && keyed(p + 1) == 2 && keyed(nat(three)) == 0) * 100",
    "}",
    "fn int_zero() -> Int { let z : Int = 0; z }",
    'extern "C" trampoline "reussir_main" = main;',
]
open(sys.argv[1], "w").write("\n".join(lines) + "\n")
