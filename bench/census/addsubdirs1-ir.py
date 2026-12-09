#!/usr/bin/env python3
"""Subtract a zero-iteration Callgrind trace from a directory-walk trace.

Print exclusive instructions by symbol and caller-to-callee edge costs.
The bytecode interpreter and Lisp apply gates share symbols across callers,
so the flat exclusive totals are not a Lisp-level call attribution.
"""

import argparse
from collections import Counter
import re
import subprocess


def read_trace(filename, symbols=None):
    names = {}
    exclusive = Counter()
    inclusive = Counter()
    calls = Counter()
    current = None
    callee = None
    edge = 0

    def resolve(field):
        match = re.fullmatch(r"\((\d+)\)(?: (.*))?", field)
        if not match:
            return symbolize(field)
        key, value = match.groups()
        if value is not None:
            names[key] = symbolize(value)
        return names.get(key, field)

    def symbolize(name):
        address, separator, context = name.partition("'")
        if symbols and re.fullmatch(r"0x[0-9a-fA-F]+", address):
            name = symbols.get(int(address, 16), address) + separator + context
        return name

    with open(filename) as trace:
        for line in trace:
            line = line.strip()
            if line.startswith("fn="):
                current = resolve(line[3:])
                edge = 0
            elif line.startswith("cfn="):
                callee = resolve(line[4:])
            elif line.startswith("calls="):
                edge = int(line[6:].split()[0])
            elif line and line[0] in "0123456789*+-" and current:
                _, ir, *_ = line.split()
                if edge:
                    calls[current, callee] += edge
                    inclusive[current, callee] += int(ir)
                    edge = 0
                else:
                    exclusive[current] += int(ir)
    return exclusive, inclusive, calls


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("zero")
    parser.add_argument("sample")
    parser.add_argument("iterations", type=int)
    parser.add_argument("--match", default=".*")
    parser.add_argument("--binary", help="resolve numeric PCs from this ELF's symbols")
    args = parser.parse_args()
    symbols = {}
    if args.binary:
        for line in subprocess.check_output(["nm", args.binary], text=True).splitlines():
            fields = line.split(maxsplit=2)
            if len(fields) == 3 and fields[1] in ("t", "T"):
                symbols[int(fields[0], 16)] = fields[2]
    base = read_trace(args.zero, symbols)
    sample = read_trace(args.sample, symbols)
    exclusive, inclusive, calls = sample
    for measured, baseline in zip(sample, base):
        measured.subtract(baseline)
    pattern = re.compile(args.match)
    print("Exclusive Ir/walk\tSymbol")
    for name, ir in exclusive.most_common():
        if ir and pattern.search(name):
            print(f"{ir / args.iterations:.1f}\t{name}")
    print("Inclusive edge Ir/walk\tCalls/walk\tCaller\tCallee")
    for (caller, callee), ir in inclusive.most_common():
        if ir and (pattern.search(callee) or pattern.search(caller)):
            print(f"{ir / args.iterations:.1f}\t{calls[caller, callee] / args.iterations:.1f}"
                  f"\t{caller}\t{callee}")


if __name__ == "__main__":
    main()
