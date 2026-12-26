#!/usr/bin/env python3
"""Inventory executable marked examples and definition headings in Lispref chapters."""
import argparse, json, re
from pathlib import Path

CHAPTERS = ("eval", "control", "variables", "functions", "macros", "customize", "loading", "compile")
BLOCK = re.compile(r"@(example|lisp)\b(.*?)@end \1", re.S)
DEF = re.compile(r"@(defun|defmacro|defmac|defspec|defvar|defopt|deffn)\s+(?:\{([^}]*)\}|([^\s{}]+))(?:\s+([^\n]*))?")
MARK = re.compile(r"@(result|error|print|expansion)\s*(?:\{\})?")
OUTPUT = re.compile(r"@(result|error|print|expansion)\s*(?:\{\})?")

def example_inputs(body):
    """Return candidate Lisp inputs ending at result/error/print markers."""
    tokens = re.compile(r"(@group\b|@end group\b|@(?:result|error|print|expansion)\s*(?:\{\})?)")
    pieces = tokens.split(body)
    pending, group_parts, inputs = [], [], []
    in_group = False
    skip_output = False

    def clean(source):
        source = re.sub(r"@[A-Za-z-]+\{([^{}]*)\}", r"\1", source)
        source = source.replace("@@", "@").replace("@\\", "\\")
        lines = []
        for line in source.splitlines():
            line = line.split(";", 1)[0].strip()
            if line and not line.startswith(";;"):
                lines.append(line)
        return "\n".join(lines).strip()

    def prompt_only(source):
        return bool(re.match(r"^[A-Z][A-Za-z ]*:\s+", clean(source)))

    for piece in pieces:
        if piece == "@group":
            in_group, skip_output, group_parts = True, False, []
        elif piece == "@end group":
            if not skip_output and not prompt_only("".join(group_parts)):
                pending.extend(group_parts)
            in_group, group_parts = False, []
        elif OUTPUT.fullmatch(piece):
            current = "".join(group_parts)
            if not prompt_only(current):
                pending.extend(group_parts)
            source = clean("".join(pending))
            if source:
                inputs.append(source)
            pending, group_parts, skip_output = [], [], True
        elif in_group and not skip_output:
            group_parts.append(piece)
    return inputs


def inventory(root):
    out = {"forms": [], "definitions": []}
    for chapter in CHAPTERS:
        path = root / f"{chapter}.texi"
        text = path.read_text(encoding="utf-8")
        for match in BLOCK.finditer(text):
            body = match.group(2)
            if MARK.search(body):
                out["forms"].append({"chapter": chapter, "line": text.count("\n", 0, match.start()) + 1,
                                     "kind": match.group(1), "text": body.strip(), "inputs": example_inputs(body)})
        for match in DEF.finditer(text):
            kind = match.group(1)
            bracketed, plain, tail = match.group(2), match.group(3), (match.group(4) or "").strip()
            if kind == "deffn":
                fields = tail.split(None, 1)
                name = fields[0] if fields else ""
                args = fields[1] if len(fields) > 1 else ""
                category = bracketed or plain
            else:
                name, args = (bracketed or plain or ""), tail
            out["definitions"].append({"chapter": chapter, "line": text.count("\n", 0, match.start()) + 1,
                                       "kind": kind, "category": bracketed or plain if kind == "deffn" else None,
                                       "name": name, "args": args})
    return out

def emit_test(chapter, blocks, destination):
    """Write one parity row that evaluates this chapter's extracted inputs in order."""
    rows = []
    skipped_timing = 0
    for block in blocks:
        answers = re.findall(r"Enter an integer:\s*(\d+)", block["text"])
        for index, source in enumerate(block["inputs"], 1):
            if re.search(r"\(silly-loop\s+50000000\)", source):
                skipped_timing += 1
                continue
            if "read-number" in source and answers:
                rows.extend((block["line"], index, source, answer) for answer in answers)
            else:
                rows.append((block["line"], index, source, None))
    lines = [";;; generated manual examples -*- lexical-binding: t; -*-", "",
             "(defun cxman2-manual-run (source lexical-p freeze-time minibuffer-input normalize-autoload)",
             "  (let ((position 0) value failure answer",
             "        (real-format-time-string (and freeze-time (symbol-function 'format-time-string)))",
             "        (real-read-from-minibuffer (and minibuffer-input (symbol-function 'read-from-minibuffer)))",
             "        (output (generate-new-buffer \" *cxman2-output*\")))",
             "    (unwind-protect",
             "        (progn",
             "          (when minibuffer-input",
             "            (fset 'read-from-minibuffer (lambda (&rest _) minibuffer-input)))",
             "          (when freeze-time",
             "            (fset 'format-time-string",
             "                  (lambda (format &optional time zone)",
             "                    (funcall real-format-time-string format",
             "                             (or time (encode-time 0 0 0 1 1 2000)) zone))))",
             "          (condition-case err",
             "              (let ((standard-output output)",
             "                    (messages-buffer-name (buffer-name output))",
             "                    (message-log-max t))",
             "                (while (< position (length source))",
             "                  (let ((read-result (read-from-string source position)))",
             "                    (setq value (eval (car read-result) lexical-p)",
             "                          position (cdr read-result)))))",
             "            (error (setq failure (list (car err) (cdr err))))",
             "            (quit (setq failure '(quit)))",
             "            (no-catch (setq failure (list 'no-catch err))))",
             "          (when (and normalize-autoload (null failure))",
             "            (setq value (list 'autoload-p (autoloadp value))))",
             "          (setq answer",
             "                (if failure (list 'ERR failure)",
             "                  (list 'VALUE value (with-current-buffer output (buffer-string))))))",
             "      (when real-format-time-string (fset 'format-time-string real-format-time-string))",
             "      (when real-read-from-minibuffer (fset 'read-from-minibuffer real-read-from-minibuffer))",
             "      (when (buffer-live-p output) (kill-buffer output)))",
             "    answer))", ""]
    if any("thunk-let" in source for _, _, source, _ in rows):
        lines.append("(require 'thunk)")
        lines.append("")
    for line, index, source, minibuffer_input in rows:
        label = f"{chapter}:{line}:{index}"
        if minibuffer_input is not None:
            label += f":input{minibuffer_input}"
        lexical_p = "t" if ("thunk-let" in source or ":documentation" in source) else "nil"
        freeze_time = "t" if ("format-time-string" in source or "current-time-string" in source) else "nil"
        input_arg = "nil" if minibuffer_input is None else json.dumps(minibuffer_input)
        normalize_autoload = "t" if "symbol-function 'run-prolog" in source else "nil"
        lines.append(f"(prin1 (list {json.dumps(label)} (cxman2-manual-run {json.dumps(source, ensure_ascii=False)} {lexical_p} {freeze_time} {input_arg} {normalize_autoload})))")
        lines.append("(terpri)")
    destination.write_text("\n".join(lines) + "\n", encoding="utf-8")


if __name__ == "__main__":
    ap = argparse.ArgumentParser()
    ap.add_argument("root", type=Path, help="doc/lispref directory")
    ap.add_argument("--json", action="store_true")
    ap.add_argument("--inputs", action="store_true", help="print extracted candidate Lisp inputs")
    ap.add_argument("--emit-dir", type=Path, help="write one test/NAME.el per chapter with extracted inputs")
    args = ap.parse_args()
    data = inventory(args.root)
    if args.json:
        print(json.dumps(data, ensure_ascii=False))
    elif args.emit_dir:
        args.emit_dir.mkdir(parents=True, exist_ok=True)
        for chapter in CHAPTERS:
            blocks = [block for block in data["forms"] if block["chapter"] == chapter]
            if blocks:
                emit_test(chapter, blocks, args.emit_dir / f"par-cxman2-manual-{chapter}.el")
        print(f"blocks={len(data['forms'])} inputs={sum(len(x['inputs']) for x in data['forms'])} timing_rows_skipped={sum(1 for x in data['forms'] for src in x['inputs'] if re.search(r'\(silly-loop\s+50000000\)', src))}")
    elif args.inputs:
        for block in data["forms"]:
            for index, form in enumerate(block["inputs"], 1):
                print(f"{block['chapter']}:{block['line']}:{index}\t{form}")
    else:
        print(f"forms={len(data['forms'])} definitions={len(data['definitions'])}")
        for x in data["definitions"]: print(f"{x['chapter']}:{x['line']} @{x['kind']} {x['name']} {x['args']}")
