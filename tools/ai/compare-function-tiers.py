#!/usr/bin/env python3
"""List every live callable kind transition to bytecode between two dump censuses.

Usage: compare-function-tiers.py BASE.tsv CANDIDATE.tsv
Input comes from dump-function-tiers.el. Output is TSV, suitable for keeping
with benchmark evidence; pending/failed FX states never count as VM records.
"""
import csv
import sys


def read(path):
    with open(path, encoding="utf-8") as stream:
        return {row[0]: row[1:] for row in csv.reader(stream, delimiter="\t")
                if len(row) == 4}


def compare(before, after):
    for name in sorted(before.keys() & after.keys()):
        old, new = before[name], after[name]
        if old[0] != "bytecode" and new[0] == "bytecode":
            yield [name, old[0], old[1], new[0], old[2], new[2]]


if __name__ == "__main__":
    if len(sys.argv) != 3:
        raise SystemExit(__doc__)
    writer = csv.writer(sys.stdout, delimiter="\t", lineterminator="\n")
    writer.writerow(["name", "before", "selector", "after", "before-owner", "after-owner"])
    writer.writerows(compare(read(sys.argv[1]), read(sys.argv[2])))
