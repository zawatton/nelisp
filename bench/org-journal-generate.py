#!/usr/bin/env python3
"""Write a deterministic 500,000-character Japanese Org journal to stdout."""

import argparse
import sys

parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument("--positions", action="store_true", help="write link start positions as Lisp")
args = parser.parse_args()

headings = 2500
links = 350
kinds = (
    "https://example.org/journal/{0}",
    "file:notes/日記{0}.org",
    "[[id:journal-{0}][以前の日記]]",
    "mailto:journal{0}@example.org",
    "[[https://example.org/archive/{0}][資料と参考文献]]",
)
paragraph = "今日は資料を読み、作業の経過を記録した。次回は前回の記録を確認してから、調査の続きを始める。"
entries = []
positions = []
offset = 0
for index in range(headings):
    entry = (
        f"* 日記 {index + 1}\n"
        f"<2026-11-{index % 28 + 1:02d}>\n"
        "- 資料を整理する\n- 予定を確認する\n\n"
        + paragraph * 3 + "\n"
    )
    if (index + 1) * links // headings > index * links // headings:
        number = (index + 1) * links // headings
        positions.append(offset + len(entry) + 2)
        entry += "\n" + kinds[number % len(kinds)].format(number) + "\n"
    entries.append(entry)
    offset += len(entry) + 1

journal = "\n".join(entries)
padding = 500000 - len(journal) - 2
assert padding >= 0
if args.positions:
    print("(" + " ".join(map(str, positions)) + ")")
else:
    sys.stdout.write(journal + "\n" + (paragraph * (1 + padding // len(paragraph)))[:padding] + "\n")
