"""NeLisp fast VM samples on r127, Linux x86-64. See study for register check."""
import bisect
import collections
import json
import pathlib
import re
import sys

ids = {}
for path in pathlib.Path("lisp").glob("nelisp-fxir-native-*data.el"):
    for line in path.read_text().splitlines():
        match = re.match(r"\s*'?\(+([^ ]+) (\d+) ", line)
        if match:
            ids["nc_" + match[2]] = match[1]
rows = []
for line in open(sys.argv[1]):
    address, kind, symbol = line.split()[:3]
    if kind == "T":
        rows.append((int(address, 16), ids.get(symbol, symbol)))


def name(pc):
    i = bisect.bisect_right(rows, (pc, "\uffff")) - 1
    return rows[i][1] if 0 <= i < len(rows)-1 else "unknown"


ops = json.load(open("test/fixtures/native-bytecode/gnu-31.1-opcodes.json"))["opcodes"]
counts = collections.Counter()
stacks = collections.Counter()
fast = dict((n, a) for a, n in rows)["wf_bytecode_w_fast_run"]
for line in sys.stdin:
    pc, raw, *stack = line.split()
    pc = int(pc, 16)
    leaf = name(pc)
    stacks[leaf, *(name(int(s, 16)) for s in stack)] += 1
    if leaf == "wf_bytecode_w_fast_run":
        op = int(raw)
        op = 192 if op >= 192 else op & ~7 if op < 48 else op
        counts["entry" if pc <= fast + 0x220 else ops[op] or str(op)] += 1
for k, n in counts.most_common():
    print(n, k, file=sys.stderr)
for stack, n in stacks.most_common():
    print(n, *stack)
