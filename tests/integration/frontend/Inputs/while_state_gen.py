#!/usr/bin/env python3
"""Generate `while` programs that test the uniqueness of loop state.

Each program is one exported function g<k>(n: u64) -> u64 with a `while`
loop. The state has a counter and one to three counted members. Each member
gets a type, a way to share its initial value, and the value that the body
yields for it. The tests compile the file at -Onone and at -Oaggressive, run
both builds, and compare the printed results. A wrong uniqueness assumption
changes a value that another reference holds, or frees a box in use.

usage: while_state_gen.py <out.rr> <out.c> <functions> <seed>
"""
import random
import sys

PRELUDE = """import core::intrinsic::array;
import core::intrinsic::cell;

struct Acc { n: i64, m: i64 }
pub enum List { Nil, Cons(i64, List) }
struct HA { f: [i64; 4] }
struct HR { f: Acc }
struct HL { f: List }

fn sA(a: [i64; 4]) -> i64 { array::get(a, 0) + array::get(a, 1) * 3 + array::get(a, 2) * 5 + array::get(a, 3) * 7 }
fn sQ(a: Arc<[i64; 4]>) -> i64 { array::get(a, 0) + array::get(a, 1) * 3 + array::get(a, 2) * 5 + array::get(a, 3) * 7 }
fn sR(r: Acc) -> i64 { r.n + r.m * 11 }
fn sL(l: List, acc: i64) -> i64 { match l { List::Nil => acc, List::Cons(h, t) => sL(t, (acc * 3 + h) % 1000003) } }
fn pA(a: [i64; 4], k: u64) -> [i64; 4] { if k == 0 { a } else { pA(a, k - 1) } }
fn pQ(a: Arc<[i64; 4]>, k: u64) -> Arc<[i64; 4]> { if k == 0 { a } else { pQ(a, k - 1) } }
fn pR(a: Acc, k: u64) -> Acc { if k == 0 { a } else { pR(a, k - 1) } }
fn pL(a: List, k: u64) -> List { if k == 0 { a } else { pL(a, k - 1) } }
fn kA(a: [i64; 4], c: Cell<[i64; 4]>) -> [i64; 4] { cell::set(c, a); a }
fn kQ(a: Arc<[i64; 4]>, c: Cell<Arc<[i64; 4]>>) -> Arc<[i64; 4]> { cell::set(c, a); a }
fn kR(a: Acc, c: Cell<Acc>) -> Acc { cell::set(c, a); a }
fn kL(a: List, c: Cell<List>) -> List { cell::set(c, a); a }
"""

TYPES = {
    "A": dict(ty="[i64; 4]", holder="HA"),
    "Q": dict(ty="Arc<[i64; 4]>", holder=None),
    "R": dict(ty="Acc", holder="HR"),
    "L": dict(ty="List", holder="HL"),
}


def fresh(t, c):
    return {
        "A": f"array::splat<[i64; 4]>({c})",
        "Q": f"array::splat<Arc<[i64; 4]>>({c})",
        "R": f"Acc {{ n: {c}, m: {c} }}",
        "L": f"List::Cons {{ {c}, List::Nil }}",
    }[t]


def update(t, x, c):
    return {
        "A": f"array::set({x}, (i % 4) as i64, (i as i64) * 2 + {c})",
        "Q": f"array::set({x}, (i % 4) as i64, (i as i64) * 2 + {c})",
        "R": f"Acc {{ n: {x}.n + 1, m: {x}.m * 3 % 1009 + (i as i64) }}",
        "L": f"List::Cons {{ (i as i64) + {c}, {x} }}",
    }[t]


def digest(t, x):
    return f"sL({x}, 0)" if t == "L" else f"s{t}({x})"


INITS = ["fresh", "fresh", "kept", "captured", "field", "same", "param", "param_kept"]
BODIES = ["upd", "upd", "keep", "swap", "outer", "cell", "call", "callkeep", "field", "inner"]


def program(rng, k):
    nm = rng.choice([1, 2, 2, 3])
    members = []
    for j in range(nm):
        t = rng.choice("AAQRL")
        members.append(dict(t=t, init=rng.choice(INITS), body=rng.choice(BODIES), c=rng.randint(1, 9)))
    # One parameter at most, and `same` needs an earlier member of its type.
    seen_param = False
    for j, m in enumerate(members):
        if m["init"].startswith("param"):
            if seen_param:
                m["init"] = "fresh"
            seen_param = True
        if m["init"] == "same" and not any(o["t"] == m["t"] and o["init"] == "fresh" for o in members[:j]):
            m["init"] = "kept"
        if m["init"] == "field" and TYPES[m["t"]]["holder"] is None:
            m["init"] = "kept"
        if m["body"] == "field" and TYPES[m["t"]]["holder"] is None:
            m["body"] = "upd"
        if m["body"] == "swap" and not any(o is not m and o["t"] == m["t"] for o in members):
            m["body"] = "upd"

    pre, post, body_stmts, inits, yields = [], [], [], [], []
    param = None
    for j, m in enumerate(members):
        t, c, ty = m["t"], m["c"], TYPES[m["t"]]["ty"]
        x = f"m{j}"
        init = m["init"]
        if init == "fresh":
            pre.append(f"let s{j} = {fresh(t, c)};")
            inits.append(f"s{j}")
        elif init == "kept":
            pre.append(f"let s{j} = {fresh(t, c)};")
            inits.append(f"s{j}")
            post.append(digest(t, f"s{j}"))
        elif init == "captured":
            pre.append(f"let s{j} = {fresh(t, c)};")
            pre.append(f"let f{j} = |z: i64| {digest(t, f's{j}')} + z;")
            inits.append(f"s{j}")
            post.append(f"f{j}(0)")
        elif init == "field":
            pre.append(f"let h{j} = {TYPES[t]['holder']} {{ f: {fresh(t, c)} }};")
            inits.append(f"h{j}.f")
            post.append(digest(t, f"h{j}.f"))
        elif init == "same":
            src = next(i for i, o in enumerate(members[:j]) if o["t"] == t and o["init"] == "fresh")
            inits.append(f"s{src}")
            post.append(digest(t, f"s{src}"))
        else:
            param = (j, m)
            inits.append("p")

        body = m["body"]
        if body == "upd":
            yields.append(update(t, x, c))
        elif body == "keep":
            yields.append(x)
        elif body == "swap":
            other = next(i for i, o in enumerate(members) if i != j and o["t"] == t)
            yields.append(f"m{other}")
        elif body == "outer":
            pre.append(f"let o{j} = {fresh(t, c + 1)};")
            post.append(digest(t, f"o{j}"))
            yields.append(f"if i % 2 == 0 {{ o{j} }} else {{ {update(t, x, c)} }}")
        elif body == "cell":
            pre.append(f"let c{j} = cell::alloc({fresh(t, 0)});")
            body_stmts.append(f"cell::set(c{j}, {x});")
            post.append(digest(t, f"cell::get(c{j})"))
            yields.append(update(t, x, c))
        elif body == "call":
            yields.append(update(t, f"p{t}({x}, i % 3)", c))
        elif body == "callkeep":
            pre.append(f"let c{j} = cell::alloc({fresh(t, 0)});")
            post.append(digest(t, f"cell::get(c{j})"))
            yields.append(update(t, f"k{t}({x}, c{j})", c))
        elif body == "field":
            pre.append(f"let g{j} = {TYPES[t]['holder']} {{ f: {fresh(t, c + 2)} }};")
            post.append(digest(t, f"g{j}.f"))
            yields.append(f"if i % 2 == 0 {{ g{j}.f }} else {{ {update(t, x, c)} }}")
        elif body == "inner":
            body_stmts.append(
                f"let (z{j}, y{j}) = while [z{j} = i - i, y{j} = {x}] (z{j} < 2) {{ (z{j} + 1, {update(t, f'y{j}', c)}) }};")
            yields.append(f"y{j}")

    cond = "i < n"
    if rng.random() < 0.3:
        j = rng.randrange(nm)
        cond = f"if {digest(members[j]['t'], f'm{j}')} > -1000000000 {{ i < n }} else {{ false }}"

    names = ", ".join(f"m{j}" for j in range(nm))
    binds = ", ".join(f"m{j} = {init}" for j, init in enumerate(inits))
    finals = [digest(m["t"], f"m{j}") for j, m in enumerate(members)] + post
    lines = []
    params = "n: u64"
    if param:
        pj, pm = param
        params = f"p: {TYPES[pm['t']]['ty']}, n: u64"
    fname = f"g{k}_in" if param else f"g{k}"
    lines.append(f"fn {fname}({params}) -> i64 {{" if param else f"pub fn {fname}({params}) -> u64 {{")
    lines += ["    " + s for s in pre]
    lines.append(f"    let (i, {names}) = while [i = 0, {binds}] ({cond}) {{")
    lines += ["        " + s for s in body_stmts]
    lines.append(f"        (i + 1, {', '.join(yields)})")
    lines.append("    };")
    total = " + ".join(f"({d}) % 1000003" for d in finals)
    if param:
        lines.append(f"    {total} + i as i64")
        lines.append("}")
        pj, pm = param
        lines.append(f"pub fn g{k}(n: u64) -> u64 {{")
        lines.append(f"    let x = {fresh(pm['t'], pm['c'])};")
        if pm["init"] == "param_kept":
            lines.append(f"    let r = g{k}_in(x, n);")
            lines.append(f"    (r + ({digest(pm['t'], 'x')}) % 1000003) as u64")
        else:
            lines.append(f"    g{k}_in(x, n) as u64")
        lines.append("}")
    else:
        lines.append(f"    ({total} + i as i64) as u64")
        lines.append("}")
    lines.append(f'extern "C" trampoline "g{k}" = g{k};')
    shape = ";".join(f"{m['t']}:{m['init']}:{m['body']}" for m in members)
    return "\n".join(lines), shape


DRIVER = """#include <stdint.h>
#include <stdio.h>
%s
int main(void) {
  for (uint64_t n = 0; n < 7; ++n) {
%s
  }
  return 0;
}
"""


def main():
    out_rr, out_c, count, seed = sys.argv[1], sys.argv[2], int(sys.argv[3]), int(sys.argv[4])
    rng = random.Random(seed)
    funcs, decls, calls = [], [], []
    for k in range(count):
        text, shape = program(rng, k)
        funcs.append(f"// {shape}\n{text}")
        decls.append(f"extern uint64_t g{k}(uint64_t);")
        calls.append(f'    printf("g{k} %llu %llu\\n", (unsigned long long)n, (unsigned long long)g{k}(n));')
    with open(out_rr, "w") as f:
        f.write(PRELUDE + "\n" + "\n\n".join(funcs) + "\n")
    with open(out_c, "w") as f:
        f.write(DRIVER % ("\n".join(decls), "\n".join(calls)))


if __name__ == "__main__":
    main()
