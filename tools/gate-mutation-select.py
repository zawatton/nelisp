#!/usr/bin/env python3
"""Select the gate-mutation rows related to the diff against a base.

Called by tools/nelisp-gate-mutation.sh when NELISP_GATE_MUTATION_BASE is set
(pull requests; owner decision 2026-12-25: related rows on pull requests,
every row once a night).  Reads the candidate rows on stdin, writes the
selected ones to --out, prints reasons on stdout.  Any failure to read the
base is a nonzero exit, never an empty selection.

A row is selected when
  definition  its FILE differs from the base and, for an .el file, a
              definition the sed expression changes is also a definition a
              diff hunk touches (old or new side);
  file        its FILE differs from the base and is not an .el file;
  table       its text is not in the base's row table;
  fail-open   its FILE differs and the definitions cannot be determined;
  cheap       the harness or gate dispatch changed and the row's weight is at
              most CHEAP_ROW_MAX_SECONDS.
The selection is advisory for a pull request only: the nightly full sweep
catches what a per-definition view cannot (a changed caller or macro).
"""
import argparse
import os
import re
import subprocess
import sys

CHEAP_ROW_MAX_SECONDS = 60
TABLE = "tools/gate-mutations.txt"
WEIGHTS = "tools/gate-mutation-weights.txt"
# A change here puts every verdict in question; only the cheap rows are added.
DISPATCH_FILES = (
    "tools/nelisp-gate-mutation.sh",
    "tools/gate-mutation-shard.awk",
    "tools/gate-mutation-select.py",
    "Makefile",
    "tools/ai/nelisp-ai.sh",
)
# Any indentation and quoting: native kernels are quoted lists of defuns.
DEFINITION = re.compile(
    r"^\s*['`(]*\((?:defun|defmacro|defsubst|defconst|defvar|cl-def[a-z]+|"
    r"define-[^\s()]+)\s+'?\(?([^\s()]+)")


def fail(message):
    sys.exit("gate-mutation select: " + message)


def git(*args):
    p = subprocess.run(["git", *args], capture_output=True)
    if p.returncode != 0:
        fail("git %s failed: %s" % (args[0], p.stderr.decode(errors="replace").strip()))
    return p.stdout.decode("latin-1")


def table_rows(text):
    return [l for l in text.split("\n") if l.strip() and not l.startswith("#")]


def base_file(base, path):
    """Text of PATH in BASE, or None when BASE does not have it."""
    if not git("ls-tree", "--name-only", base, "--", path).strip():
        return None
    return git("cat-file", "blob", "%s:%s" % (base, path))


def definitions(lines):
    """For each line, the name of the nearest definition at or above it."""
    current, out = None, []
    for line in lines:
        m = DEFINITION.match(line)
        if m:
            current = m.group(1)
        out.append(current)
    return out


def changed_definitions(base, path):
    """Definitions touched by the diff of PATH, and whether some code line of
    a hunk has no enclosing definition (a top-level form such as a `require';
    comment lines above the first definition do not count)."""
    old = base_file(base, path)
    old = old.split("\n") if old is not None else []
    new = []
    if os.path.exists(path):
        with open(path, encoding="latin-1", newline="") as f:
            new = f.read().split("\n")
    sides = [(old, definitions(old)), (new, definitions(new))]
    names, outside = set(), False
    diff = git("diff", "-U0", "--no-renames", "--no-ext-diff", "--no-textconv",
               "--no-color", "-a", base, "--", path)
    for m in re.finditer(r"^@@ -(\d+)(?:,(\d+))? \+(\d+)(?:,(\d+))? @@", diff, re.M):
        for (lines, defs), start, count in ((sides[0], m[1], m[2]), (sides[1], m[3], m[4])):
            for i in range(int(start) - 1, int(start) - 1 + int(1 if count is None else count)):
                if i >= len(lines) or not lines[i].strip():
                    continue
                if defs[i] is None:
                    outside = outside or not lines[i].lstrip().startswith(";")
                else:
                    names.add(defs[i])
    return names, outside


def row_definitions(path, expr, defs):
    """(names, None) for the definitions EXPR changes in PATH, or (None, why).
    The file is only read; sed writes to a pipe."""
    mutated = subprocess.run(["sed", "-e", expr, "--", path], capture_output=True)
    if mutated.returncode != 0:
        return None, "the sed expression cannot be applied"
    diff = subprocess.run(["diff", "--", path, "-"], input=mutated.stdout, capture_output=True)
    if diff.returncode == 0:
        return None, "the sed expression changes nothing"
    if diff.returncode != 1:
        fail("diff of %s failed" % path)
    names = set()
    for m in re.finditer(rb"^(\d+)(?:,(\d+))?([acd])\d", diff.stdout, re.M):
        first = int(m[1])
        last = int(m[2] or m[1])
        for n in range(first, last + 1):
            name = defs[n - 1] if 0 < n <= len(defs) else None
            if name is None:
                return None, "no enclosing definition at line %d" % n
            names.add(name)
    return (names, None) if names else (None, "no changed line found")


def weights(all_rows):
    """Seconds per row text (None when unweighted) and the median weight."""
    known = {}
    if os.path.exists(WEIGHTS):
        with open(WEIGHTS) as f:
            for line in f:
                if line.strip() and not line.startswith("#") and "\t" in line:
                    key, _, secs = line.rstrip("\n").partition("\t")
                    known[key] = int(secs)
    counts, per_row = {}, {}
    for row in all_rows:
        fields = row.split("|")
        stem = "|".join(fields[:2])
        counts[stem] = counts.get(stem, 0) + 1
        per_row[row] = known.get("%s|%d" % (stem, counts[stem]))
    ordered = sorted(known.values())
    median = ordered[(len(ordered) - 1) // 2] if ordered else 1
    return per_row, max(median, 1)


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--base", required=True)
    ap.add_argument("--out", required=True)
    args = ap.parse_args()
    base = args.base
    if base.startswith("-"):
        fail("bad base '%s'" % base)
    git("rev-parse", "--verify", "--quiet", base + "^{tree}")
    changed = set(git("diff", "--name-only", "--no-renames", "-z", base, "--").split("\0")) - {""}
    rows = table_rows(sys.stdin.buffer.read().decode("latin-1"))
    with open(TABLE, encoding="latin-1", newline="") as f:
        all_rows = table_rows(f.read())
    per_row, median = weights(all_rows)

    old_rows = None
    if TABLE in changed:
        old_table = base_file(base, TABLE)
        old_rows = set(table_rows(old_table or ""))
    dispatch = sorted(changed.intersection(DISPATCH_FILES))

    cache, selected = {}, []
    counts = dict.fromkeys(("definition", "file", "table", "fail-open", "cheap"), 0)
    for row in rows:
        gate, path, expr = row.split("|")[:3]
        reason = None
        if path in changed and not path.endswith(".el"):
            reason = "file"
        elif path in changed:
            if path not in cache:
                names, outside = changed_definitions(base, path)
                defs = []
                if os.path.exists(path):
                    with open(path, encoding="latin-1", newline="") as f:
                        defs = definitions(f.read().split("\n"))
                cache[path] = (names, outside, defs)
            names, outside, defs = cache[path]
            mine, why = row_definitions(path, expr.encode("latin-1"), defs)
            if mine is not None and mine & names:
                reason = "definition"
            elif mine is None or outside:
                reason = "fail-open"
                print("gate-mutation: fail-open %s %s (%s)" % (
                    gate, path, why or "a changed line has no enclosing definition"))
        if reason is None and old_rows is not None and row not in old_rows:
            reason = "table"
        if (reason is None and dispatch and per_row.get(row) is not None
                and per_row[row] <= CHEAP_ROW_MAX_SECONDS):
            reason = "cheap"
        if reason is not None:
            counts[reason] += 1
            selected.append(row)

    seconds = sum(median if per_row.get(r) is None else per_row[r] for r in selected)
    if dispatch:
        print("gate-mutation: %s changed; rows of at most %d s are added"
              % (", ".join(dispatch), CHEAP_ROW_MAX_SECONDS))
    print("gate-mutation: selected %d of %d rows, estimated %d s (%s)" % (
        len(selected), len(rows), seconds,
        " ".join("%s=%d" % kv for kv in counts.items())))
    with open(args.out, "w", encoding="latin-1", newline="") as f:
        f.write("".join(r + "\n" for r in selected))


if __name__ == "__main__":
    main()
