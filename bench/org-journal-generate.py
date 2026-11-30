#!/usr/bin/env python3
"""Write a deterministic 500,000-character Japanese Org journal to stdout."""

import argparse
import sys

parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument("--positions", action="store_true", help="write link start positions as Lisp")
parser.add_argument("--profile", choices=("mixed", "plain", "ascii", "structure"),
                    default="mixed", help="select text features for comparative benchmarks")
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
ascii_prose = (
    "今日は review build status and fix failing tests. "
    "明日は check source files, run the report, and send feedback."
)
structures = (
    ":PROPERTIES:\n:STATUS: 確認中\n:END:\n",
    "| 項目 | 担当 | status |\n| 資料 | 佐藤 | open |\n",
    "#+begin_src text\nrun checks for build status\n#+end_src\n",
    "1. 日程を確認する\n2. report を更新する\n",
)
entries = []
positions = []
offset = 0
for index in range(headings):
    entry = (
        f"* 日記 {index + 1}\n"
        f"<2026-11-{index % 28 + 1:02d}>\n"
        "- 資料を整理する\n- 予定を確認する\n\n"
    )
    body = ascii_prose if args.profile in ("ascii", "mixed") else paragraph * 3
    if args.profile in ("structure", "mixed") and index % 3 == 0:
        body = structures[index // 3 % len(structures)] + "\n" + paragraph
    entry += body + "\n"
    if (index + 1) * links // headings > index * links // headings:
        number = (index + 1) * links // headings
        positions.append(offset + len(entry) + 2)
        kind = kinds[number % len(kinds)]
        if args.profile == "mixed" and number % len(kinds) == 1:
            kind = "[[file:notes/日記{0}.org][作業記録]]"
        entry += "\n" + kind.format(number) + "\n"
    entries.append(entry)
    offset += len(entry) + 1

journal = "\n".join(entries)
padding = 500000 - len(journal) - 2
assert padding >= 0
if args.positions:
    print("(" + " ".join(map(str, positions)) + ")")
else:
    filler = paragraph if args.profile == "plain" else paragraph + "\n"
    sys.stdout.write(journal + "\n" + (filler * (1 + padding // len(filler)))[:padding] + "\n")
