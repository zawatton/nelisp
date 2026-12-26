#!/usr/bin/env python3
"""Inventory result-bearing examples and documented names in selected LispRef chapters."""
import argparse
import json
import os
import re
from pathlib import Path

CHAPTERS = ("buffers", "positions", "markers", "text", "nonascii",
            "searching", "syntax", "parsing")
BLOCK = re.compile(r"@(example|lisp)\b(.*?)@end \1", re.S)
DEF = re.compile(
    r"@(defun|defmacro|defspec|defvar|defopt)\s+([^\s\n]+)"
    r"|@deffn\s+(?:\{[^}]*\}|[^\s]+)\s+([^\s\n]+)"
)
MARK = re.compile(r"@(?:result|error|print|output)\b|(?:^|\n)\s*;;\s*(?:=>|error|prints?)\b", re.I)

def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--src", default=os.environ.get("GNU_SRC"))
    ap.add_argument("--json", action="store_true")
    args = ap.parse_args()
    if not args.src:
        ap.error("--src or GNU_SRC is required")
    root = Path(args.src) / "doc/lispref"
    examples, definitions = [], []
    for chapter in CHAPTERS:
        path = root / f"{chapter}.texi"
        source = path.read_text(encoding="utf-8")
        for m in BLOCK.finditer(source):
            if MARK.search(m.group(2)):
                examples.append({"chapter": chapter, "kind": m.group(1),
                                 "line": source.count("\n", 0, m.start()) + 1,
                                 "form": m.group(2).strip()})
        for m in DEF.finditer(source):
            definitions.append({"chapter": chapter, "kind": m.group(1) or "deffn",
                                "name": m.group(2) or m.group(3),
                                "line": source.count("\n", 0, m.start()) + 1})
    result = {"examples": examples, "definitions": definitions}
    if args.json:
        print(json.dumps(result, ensure_ascii=False, indent=2))
    else:
        print(f"examples={len(examples)} definitions={len(definitions)}")
        for d in definitions:
            print(f"{d['chapter']}:{d['line']} {d['kind']} {d['name']}")

if __name__ == "__main__":
    main()
