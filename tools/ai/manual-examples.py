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


def _balanced_form(text: str, start: int) -> str | None:
    """Read one list/vector form from START, ignoring strings and comments."""
    pairs = {"(": ")", "[": "]"}
    if start >= len(text) or text[start] not in pairs:
        return None
    stack: list[str] = []
    in_string = escaped = comment = False
    for i in range(start, len(text)):
        ch = text[i]
        if comment:
            if ch == "\n":
                comment = False
            continue
        if in_string:
            if escaped:
                escaped = False
            elif ch == "\\":
                escaped = True
            elif ch == '"':
                in_string = False
            continue
        if ch == ";":
            comment = True
        elif ch == '"':
            in_string = True
        elif ch in pairs:
            stack.append(pairs[ch])
        elif ch in ")]":
            if not stack or stack.pop() != ch:
                return None
            if not stack:
                return text[start:i + 1].strip()
    return None


def _form_before(marked_text: str) -> str | None:
    """Best-effort extraction of the final Lisp input before one Texinfo mark."""
    lines = marked_text.splitlines()
    # A definition example is one top-level form even when its last lines
    # contain nested calls.  Keep the complete defun instead of only the body.
    for line in lines:
        candidate = line.strip()
        if candidate.startswith("(defun "):
            start = marked_text.find(candidate)
            form = _balanced_form(marked_text, start)
            if form:
                return form
    for line in reversed(lines):
        candidate = re.sub(r"^\s*(?:ELisp>|M-:\s*)", "", line).strip()
        if not candidate or candidate.startswith((";", "@", "---", "*")):
            continue
        # Ignore known transcript output and prompt annotations.
        if candidate.startswith(("Buffer:", "----------", "Debugger entered", "Quit")):
            continue
        for i, ch in enumerate(candidate):
            if ch in "([":
                form = _balanced_form(candidate, i)
                if form:
                    return form
        if re.fullmatch(r"(?:[A-Za-z_][A-Za-z0-9_:-]*|nil|t)", candidate):
            return candidate
    return None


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
                forms = []
                previous = 0
                last_form = None
                for mark in marks:
                    form = _form_before(body[previous:mark.start()])
                    if form is None:
                        # Some examples print asynchronous output after the
                        # evaluated form in the same @group (notably file
                        # notifications).  Associate that mark with the
                        # group's input expression instead of losing it.
                        group_start = body.rfind("@group", 0, mark.start())
                        group_end = body.rfind("@endgroup", 0, mark.start())
                        if group_start > group_end:
                            form = _form_before(
                                body[group_start + len("@group"):mark.start()])
                    if form is None and last_form is not None:
                        # A later result can be output produced by the last
                        # evaluated form in an ungrouped example.
                        form = last_form
                    if form is not None:
                        last_form = form
                    forms.append({"mark": mark.group(1), "form": form,
                                  "line": text.count("\n", 0, match.end() + previous) + 1})
                    previous = mark.end()
                examples.append({
                    "chapter": chapter,
                    "kind": match.group(1),
                    "line": text.count("\n", 0, match.start()) + 1,
                    "marks": [m.group(1) for m in marks],
                    "forms": forms,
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


def emit_chapter_tests(data: dict, outdir: Path, include_excluded: bool = False) -> int:
    """Emit one bounded parity row file per chapter for non-interactive forms."""
    outdir.mkdir(parents=True, exist_ok=True)
    excluded = re.compile(
        r"\b(?:read-key|read-event|read-char|read-quoted-char|read-string|"
        r"read-from-minibuffer|completing-read|read-file-name|read-buffer|"
        r"yes-or-no-p|y-or-n-p|sleep-for|sit-for|accept-process-output|"
        r"start-process|make-process|run-at-time|current-time|find-file|"
        r"write-file|save-buffer|switch-to-buffer|with-current-buffer|"
        r"selected-window|selected-frame|other-window|x-popup-menu|"
        r"message|display-prefix|create-file-buffer|make-temp-name|"
        r"make-auto-save-file-name|make-backup-file-name|set-file-modes|"
        r"file-truename|expand-file-name|substitute-in-file-name|"
        r"file-name-|network-interface-list|network-lookup-address-info|"
        r"load-average|time-convert|time-add|time-subtract|format-time-string|"
        r"lisp-mode-map|current-global-map|current-local-map|keymap-local-set|"
        r"keymap-global-set|user-login-name|user-full-name|system-name|"
        r"execute-extended-command|add-name-to-file|default-directory|"
        r"make-temp-file|make-nearby-temp-file|directory-files)\b"
    )
    by_chapter: dict[str, list[str]] = {}
    skipped = 0
    for item in data["examples"]:
        chapter = item["chapter"]
        for entry in item["forms"]:
            form = entry["form"]
            if not form or (not include_excluded and excluded.search(form)):
                skipped += 1
                continue
            by_chapter.setdefault(chapter, []).append(form)
    for chapter, forms in by_chapter.items():
        lines = [";;; generated manual candidates; one process per chapter\n"]
        if chapter == "keymaps":
            lines.extend([
                "(when (fboundp 'nelisp-stdlib-sparse-keymap-install)\n",
                "  (nelisp-stdlib-sparse-keymap-install))\n",
            ])
        for index, form in enumerate(forms, 1):
            lines.extend([
                "(let (value condition printed)\n",
                "  (with-temp-buffer\n",
                "    (let ((standard-output (current-buffer)))\n",
                "      (condition-case err\n",
                f"          (setq value (eval '{form}))\n",
                "        (error (setq condition err))))\n",
                "    (setq printed (buffer-string)))\n",
                "  (let ((print-escape-newlines t)\n",
                "        (print-escape-control-characters t))\n",
                "    (prin1 (list ", str(index),
                " (if condition\n",
                "             (list :error (car condition)\n",
                "                   (prin1-to-string (cdr condition)) printed)\n",
                "           (list :ok (prin1-to-string value) printed))))\n",
                "    (terpri)))\n",
            ])
        (outdir / f"par-cxman4-{chapter}.el").write_text("".join(lines), encoding="utf-8")
    return skipped


def main() -> None:
    ap = argparse.ArgumentParser()
    ap.add_argument("--source", default=os.environ.get("GNU_SRC"))
    ap.add_argument("--chapters", nargs="*", default=CHAPTERS)
    ap.add_argument("--summary", action="store_true")
    ap.add_argument("--emit-dir", type=Path,
                    help="write one generated parity file per chapter")
    ap.add_argument("--include-excluded", action="store_true",
                    help="emit interaction and environment dependent forms too")
    args = ap.parse_args()
    if not args.source:
        ap.error("--source or GNU_SRC is required")
    data = inventory(Path(args.source), args.chapters)
    skipped = emit_chapter_tests(data, args.emit_dir, args.include_excluded) if args.emit_dir else None
    if args.summary:
        summary = {"examples": len(data["examples"]),
                          "definitions": len(data["definitions"]),
                          "forms": sum(len(e["forms"]) for e in data["examples"]),
                          "unparsed": sum(1 for e in data["examples"]
                                          for f in e["forms"] if f["form"] is None),
                          "chapters": args.chapters}
        if skipped is not None:
            summary["skipped_for_interaction"] = skipped
        print(json.dumps(summary))
    else:
        print(json.dumps(data, ensure_ascii=False, indent=2))


if __name__ == "__main__":
    main()
