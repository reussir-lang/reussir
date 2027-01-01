"""Print the interface of a package as text.

Usage: rene inspect --commands ... | print_interface.py PACKAGE RRC
"""

import json
import subprocess
import sys

package, *rrc = sys.argv[1:]
nodes = json.load(sys.stdin)["plan"]["nodes"]
[path] = [node["artifacts"]["rri"] for node in nodes if node["package"] == package]
subprocess.run([*rrc, path, "--emit", "rri", "--ir-format", "text", "-o", "-"], check=True)
