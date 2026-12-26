#!/usr/bin/env python3
"""Inventory marked examples and definition names in GNU's Lisp manual."""

from __future__ import annotations

import argparse
import json
import os
import re
from pathlib import Path

CHAPTERS = "commands keymaps modes minibuf help files backups os processes abbrevs threads".split()
BLOCK = re.compile(r"^@(example|lisp)\s*$", re.M)
DEF = re.compile(r"^@(defun|defmacro|defspec|defvar|defopt)\s+([^\s\[]+)", re.M)
DEFFN = re.compile(r"^@deffn\s+(?:\{[^}]+\}|[^\s]+)\s+([^\s\[]+)", re.M)
MARK = re.compile(r"@(result|error|print|printed|output)\b")


def inventory(source: Path, chapters: list[str]) -> dict:
    examples, definitions = [], []
    for chapter in chapters:
        path = source / "doc/lispref" / f"{chapter}.texi"
        text = path.read_text(encoding="utf-8")
        starts = list(BLOCK.finditer(text))
        for i, match in enumerate(starts):
            end = re.search(rf"^@end\s+{match.group(1)}\s*$", text[match.end():], re.M)
            if not end:
                continue
            body_end = match.end() + end.start()
            body = text[match.end():body_end]
            marks = list(MARK.finditer(body))
            if marks:
                examples.append({
                    "chapter": chapter,
                    "kind": match.group(1),
                    "line": text.count("\n", 0, match.start()) + 1,
                    "marks": [m.group(1) for m in marks],
                    "body": body.strip(),
                })
        for match in DEF.finditer(text):
            definitions.append({"chapter": chapter, "kind": match.group(1),
                                "name": match.group(2),
                                "line": text.count("\n", 0, match.start()) + 1})
        for match in DEFFN.finditer(text):
            definitions.append({"chapter": chapter, "kind": "deffn",
                                "name": match.group(1),
                                "line": text.count("\n", 0, match.start()) + 1})
    return {"examples": examples, "definitions": definitions}


def main() -> None:
    ap = argparse.ArgumentParser()
    ap.add_argument("--source", default=os.environ.get("GNU_SRC"))
    ap.add_argument("--chapters", nargs="*", default=CHAPTERS)
    ap.add_argument("--summary", action="store_true")
    args = ap.parse_args()
    if not args.source:
        ap.error("--source or GNU_SRC is required")
    data = inventory(Path(args.source), args.chapters)
    if args.summary:
        print(json.dumps({"examples": len(data["examples"]),
                          "definitions": len(data["definitions"]),
                          "chapters": args.chapters}))
    else:
        print(json.dumps(data, ensure_ascii=False, indent=2))


if __name__ == "__main__":
    main()
