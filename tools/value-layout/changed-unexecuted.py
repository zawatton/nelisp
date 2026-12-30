#!/usr/bin/env python3
"""List changed lowered native definitions with no observed native entry.

Inputs are unit-sources.el output and Callgrind dumps from the trial binary.
An inlined definition can execute without its own native entry, so the list
is an audit queue, not a proof that no instruction from the definition ran.
"""

import argparse
from collections import Counter
import hashlib
from pathlib import Path
import re
import runpy
import subprocess


def definitions(path, retain_source=False):
    tokenizer = Path(__file__).resolve().parents[1] / "ai/word-heap-accessors.py"
    tokens = runpy.run_path(str(tokenizer))["tokens"]
    source = path.read_text()
    counts = Counter()
    result = {}
    depth = 0
    head = []
    start = 0
    for token, begin, end in tokens(source):
        if depth == 0 and token == "(":
            start = begin
            head = []
        elif depth == 1 and len(head) < 2:
            head.append(token)
        if token in ("(", "["):
            depth += 1
        elif token in (")", "]"):
            depth -= 1
            if depth == 0 and len(head) == 2 and head[0] == "defun":
                name = head[1]
                counts[name] += 1
                body = source[start:end]
                result[name, counts[name]] = (body if retain_source else hashlib.sha256(
                    body.encode("utf-8")
                ).hexdigest())
    if depth != 0:
        raise ValueError(f"Unbalanced generated unit source: {path}")
    return result


def native_symbols(binary):
    symbols = {}
    listing = subprocess.check_output(["nm", "-n", str(binary)], text=True)
    for line in listing.splitlines():
        match = re.fullmatch(r"([0-9a-fA-F]+) [tT] (\S+)", line)
        if match:
            address, name = match.groups()
            symbols[int(address, 16)] = name
    return symbols


def observed_entries(path, symbols):
    names = {}
    entered = set()
    with path.open() as stream:
        for line in stream:
            match = re.fullmatch(r"(c?fn)=\((\d+)\)(?: (.*))?\n", line)
            if match:
                kind, identifier, label = match.groups()
                if label is not None:
                    names[identifier] = label
                if kind == "fn":
                    entered.add(identifier)
    executed = set()
    for identifier in entered:
        label = names.get(identifier, "")
        if re.fullmatch(r"0x[0-9a-fA-F]+", label):
            label = symbols.get(int(label, 16), "")
        if label:
            executed.add(label)
    return executed


def audit_numeric_changes(before, after, tokens):
    """Describe each changed integer token, detecting other source changes."""
    def normalized(source):
        numbers = []
        parts = []
        cursor = 0
        for token, start, end in tokens(source):
            if re.fullmatch(r"-?[0-9]+", token):
                parts.extend((source[cursor:start], "#INTEGER#"))
                numbers.append(token)
                cursor = end
        parts.append(source[cursor:])
        return "".join(parts), numbers

    left, left_numbers = normalized(before)
    right, right_numbers = normalized(after)
    if left != right or len(left_numbers) != len(right_numbers):
        return "structural"
    deltas = Counter((a, b) for a, b in zip(left_numbers, right_numbers) if a != b)
    return ",".join(f"{a}->{b}:{count}" for (a, b), count in sorted(deltas.items()))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("base_units", type=Path)
    parser.add_argument("trial_units", type=Path)
    parser.add_argument("trial_binary", type=Path)
    parser.add_argument("callgrind", type=Path, nargs="+")
    parser.add_argument("--audit-output", type=Path,
                        help="Write one row per unobserved changed definition, with integer deltas")
    args = parser.parse_args()
    base = definitions(args.base_units, retain_source=args.audit_output is not None)
    trial = definitions(args.trial_units, retain_source=args.audit_output is not None)
    symbols = native_symbols(args.trial_binary)
    linked = set(symbols.values())
    executed = set()
    for dump in args.callgrind:
        executed.update(observed_entries(dump, symbols))
    if not executed & linked:
        parser.error("Callgrind dumps contain no recognized trial symbols")
    changed = {key for key in base.keys() | trial.keys() if base.get(key) != trial.get(key)}
    print("name\toccurrence\tchange\tnative-entry")
    audit_rows = []
    if args.audit_output is not None:
        tokenizer = Path(__file__).resolve().parents[1] / "ai/word-heap-accessors.py"
        tokens = runpy.run_path(str(tokenizer))["tokens"]
    for name, occurrence in sorted(changed):
        if name in executed:
            continue
        key = name, occurrence
        change = "added" if key not in base else "deleted" if key not in trial else "changed"
        entry = "unobserved" if name in linked else "no-symbol"
        print(f"{name}\t{occurrence}\t{change}\t{entry}")
        if args.audit_output is not None:
            details = audit_numeric_changes(base[key], trial[key], tokens) if change == "changed" else change
            audit_rows.append(f"{name}\t{occurrence}\t{details}\n")
    if args.audit_output is not None:
        args.audit_output.write_text("name\toccurrence\tinteger-deltas-or-structural\n" + "".join(audit_rows))


if __name__ == "__main__":
    main()
