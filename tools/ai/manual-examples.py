#!/usr/bin/env python3
"""Inventory executable marked examples and definition headings in Lispref chapters."""
import argparse, json, re
from pathlib import Path

CHAPTERS = ("eval", "control", "variables", "functions", "macros", "customize", "loading", "compile")
BLOCK = re.compile(r"@(example|lisp)\b(.*?)@end \1", re.S)
DEF = re.compile(r"@(defun|defmacro|defspec|defvar|defopt|deffn)\s+([^\s{}]+)(?:\s+([^\n]*))?")
MARK = re.compile(r"@(result|error|print|expansion|equiv)\s*(?:\{\})?")

def inventory(root):
    out = {"forms": [], "definitions": []}
    for chapter in CHAPTERS:
        path = root / f"{chapter}.texi"
        text = path.read_text(encoding="utf-8")
        for match in BLOCK.finditer(text):
            body = match.group(2)
            if MARK.search(body):
                out["forms"].append({"chapter": chapter, "line": text.count("\n", 0, match.start()) + 1,
                                     "kind": match.group(1), "text": body.strip()})
        for match in DEF.finditer(text):
            kind, name, args = match.group(1), match.group(2), (match.group(3) or "").strip()
            if kind == "deffn":
                category = name
                fields = args.split(None, 1)
                name = fields[0] if fields else ""
                args = fields[1] if len(fields) > 1 else ""
            out["definitions"].append({"chapter": chapter, "line": text.count("\n", 0, match.start()) + 1,
                                       "kind": kind, "name": name, "args": args})
    return out

if __name__ == "__main__":
    ap = argparse.ArgumentParser()
    ap.add_argument("root", type=Path, help="doc/lispref directory")
    ap.add_argument("--json", action="store_true")
    args = ap.parse_args()
    data = inventory(args.root)
    if args.json:
        print(json.dumps(data, ensure_ascii=False))
    else:
        print(f"forms={len(data['forms'])} definitions={len(data['definitions'])}")
        for x in data["definitions"]: print(f"{x['chapter']}:{x['line']} @{x['kind']} {x['name']} {x['args']}")
