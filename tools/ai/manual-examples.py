#!/usr/bin/env python3
"""Index marked Lisp examples and documented definitions in lispref Texinfo."""
from __future__ import annotations

import argparse
import json
import os
import re
from pathlib import Path

CHAPTERS = ("objects", "numbers", "strings", "lists", "sequences", "hash",
            "records", "symbols")
DEFS = ("defun", "defmacro", "defspec", "defvar", "defopt", "deffn")
MARK = re.compile(r"@(?:result|error|print)\{\}|(?<![<>=])=>(?![=])")


def clean_texi(s: str) -> str:
    s = re.sub(r"@c(?:omment)?\b[^\n]*", "", s)
    s = re.sub(r"@(?:group|end group)\b", "", s)
    s = re.sub(r"@(?:noindent|smallformat|end smallformat)\b", "", s)
    s = s.replace("@minus{}", "-").replace("@dots{}", "...")
    s = s.replace("@ss{}", "ẞ").replace("@ae{}", "æ").replace("@AE{}", "Æ")
    # Formatting commands around Lisp tokens are presentation only.  Iterate
    # because Texinfo often nests @r{...} around @code{...}.
    wrappers = r"@(?:r|code|samp|var|emph|dfn|kbd|key|w|sc|b|i|t)"
    for _ in range(8):
        s, n = re.subn(wrappers + r"\{([^{}]*)\}", r"\1", s)
        if not n:
            break
    return s


def definitions(text: str, chapter: str) -> list[dict[str, str]]:
    out = []
    pat = re.compile(r"@(defun|defmacro|defspec|defvar|defopt|deffn)\s+([^\n]+)")
    for m in pat.finditer(text):
        header = re.sub(r"@\w+\{([^}]*)\}", r"\1", m.group(2)).strip()
        out.append({"chapter": chapter, "kind": m.group(1), "header": header,
                    "name": header.split()[0] if header else ""})
    return out


def examples(text: str, chapter: str) -> list[dict[str, object]]:
    out = []
    blocks = re.finditer(r"@(example|lisp)\b(.*?)@end \1", text, re.S)
    for block in blocks:
        body = block.group(2)
        pos = 0
        for mark in MARK.finditer(body):
            code = clean_texi(body[pos:mark.start()]).strip()
            tail = body[mark.end():]
            expected = clean_texi(tail.splitlines()[0]).strip() if tail.splitlines() else ""
            # The marked result may be followed by additional output on that
            # line.  It is never part of the next expression.
            nl = body.find("\n", mark.end())
            pos = len(body) if nl < 0 else nl + 1
            if not code:
                continue
            # Keep only blocks that look like executable Lisp rather than prose.
            if not re.search(r"(?:^|\n)\s*(?:\(|[\w+*/!?<>=-]+(?:\s|$)|['`])", code):
                continue
            out.append({"chapter": chapter, "kind": block.group(1),
                        "line": text.count("\n", 0, block.start()) + 1,
                        "form": code, "mark": mark.group(0), "manual_result": expected})
    return out


def main() -> None:
    ap = argparse.ArgumentParser()
    ap.add_argument("--gnu-src", default=os.environ.get("GNU_SRC"))
    ap.add_argument("--chapters", nargs="*", default=list(CHAPTERS))
    ap.add_argument("--output", type=Path)
    ns = ap.parse_args()
    if not ns.gnu_src:
        ap.error("set GNU_SRC or pass --gnu-src")
    root = Path(ns.gnu_src) / "doc/lispref"
    result = {"definitions": [], "examples": []}
    for chapter in ns.chapters:
        path = root / f"{chapter}.texi"
        text = path.read_text(encoding="utf-8", errors="replace")
        result["definitions"].extend(definitions(text, chapter))
        result["examples"].extend(examples(text, chapter))
    data = json.dumps(result, ensure_ascii=False, indent=2) + "\n"
    if ns.output:
        ns.output.write_text(data, encoding="utf-8")
    else:
        print(data, end="")
    print(f"manual-examples: definitions={len(result['definitions'])} marked-forms={len(result['examples'])}", file=__import__('sys').stderr)


if __name__ == "__main__":
    main()
