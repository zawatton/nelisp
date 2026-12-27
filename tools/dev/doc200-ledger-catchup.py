#!/usr/bin/env python3
"""doc200-ledger-catchup.py [REASON]: bring tools/nelisp-doc200-tag-sites.txt in step with the tree.

Runs `make doc200-census', drops the rows it calls stale and adds the missing ones as `pending'.
A pending row is conceded, not reviewed.  Run from the root of the tree; prints the counts."""
import subprocess
import sys

LEDGER = "tools/nelisp-doc200-tag-sites.txt"
NOTE = "Added after the last ledger refresh; not yet audited."


def main():
    out = subprocess.run(["make", "doc200-census"], capture_output=True, text=True)
    lines = (out.stdout + out.stderr).splitlines()
    missing, stale, other = [], set(), []
    for line in lines:
        if not line.startswith("doc200-census: "):
            continue
        kind, _, key = line[len("doc200-census: "):].partition(" ")
        if kind == "MISSING-FROM-LEDGER":
            missing.append(key)
        elif kind == "STALE-LEDGER-ROW":
            stale.add(key)
        else:
            other.append(line)
    if not missing and not stale:
        print("nothing to do" if out.returncode == 0 else "census failed for another reason")
        return out.returncode
    rows = open(LEDGER, encoding="utf-8").read().splitlines()
    kept = [r for r in rows if "\t".join(r.split("\t")[:4]) not in stale]
    head = [r for r in kept if r.startswith("#")]
    body = [r for r in kept if not r.startswith("#")]
    if len(sys.argv) > 1:
        head.append(f"# {sys.argv[1]}: {len(stale)} stale dropped, {len(missing)} added as pending.")
    body += [f"{key}\tpending\t{NOTE}" for key in missing]
    with open(LEDGER, "w", encoding="utf-8") as f:
        f.write("\n".join(head + body) + "\n")
    print(f"stale {len(rows) - len(kept)}/{len(stale)} dropped, {len(missing)} added")
    for line in other:
        print("left:", line)
    return subprocess.run(["make", "-s", "doc200-census"], stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL).returncode


if __name__ == "__main__":
    sys.exit(main())
