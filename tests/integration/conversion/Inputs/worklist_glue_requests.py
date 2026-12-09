#!/usr/bin/env python3
"""worklist_glue_requests.py OUT.mlir SITES LENGTH [MODULE]: drops of one record.

SITES functions each drop a reference to the same recursive record, whose
name has LENGTH characters, so the signature of its drop glue is that long.
With MODULE, a file that holds one module, the functions go into that module.
"""
import sys

sites, length = int(sys.argv[2]), int(sys.argv[3])
name = "Node" + "_" * (length - 4)
lines = [
    f'!node_ = !reussir.record<compound "{name}" incomplete>',
    "!link = !reussir.nullable<!reussir.rc<!node_ shared>>",
    f'!node = !reussir.record<compound "{name}" {{ i64, !link, !link }}>',
    "!ref = !reussir.ref<!node>",
]
if len(sys.argv) > 4:
    module = open(sys.argv[4]).read().rstrip()
    assert module.endswith("}")
    lines.append(module[:-1].rstrip())
    prefix = "again"
else:
    lines.append("module {")
    prefix = "drop"
for i in range(sites):
    lines += [
        f"  func.func @{prefix}{i}(%ref: !ref) {{",
        "    reussir.ref.drop(%ref : !ref)",
        "    return",
        "  }",
    ]
lines.append("}")
open(sys.argv[1], "w").write("\n".join(lines) + "\n")
