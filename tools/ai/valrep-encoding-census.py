#!/usr/bin/env python3
"""Inventory Doc 252 encoding sites in tracked runtime and generator sources.

Default output identifies each source form and its enclosing definition.
--counts groups by definition, family and mediation. --check compares against
a saved --counts result and fails on a growing literal/ambiguous group.

Numeric status and address operands require owner review. This lexical census
includes quoted DSL and recognizer forms, but cannot resolve computed
operands, aliases, unlabelled constants or emitted machine immediates.
"""
import argparse
from bisect import bisect_right
from collections import Counter
from pathlib import Path
import re
import runpy
import subprocess

ROOT = Path(__file__).resolve().parents[2]
tokens = runpy.run_path(str(Path(__file__).with_name("word-heap-accessors.py")))["tokens"]
DEFINITIONS = {"defun", "defmacro", "defsubst", "defconst", "defvar", "cl-defun",
               "cl-defmacro", "define-inline", "define-minor-mode"}
HELPERS = {
    "nl_val_tag", "nl_word_payload", "nl_word_data", "nl_word_canon",
    "nl_imm_int", "nl_val_load", "nl_abi_word_to_rc", "nl_abi_rc_to_word",
    "nl_abi_rc2_to_word", "nl_abi_lookup_to_rc", "nl_gc_mark_word",
    "nl_sexp_clone_into", "nl_val_clone_into", "nl_word_canon_view",
    "sexp-tag", "sexp-int-unwrap", "nl_word_tag64", "nl_word_length",
    "wf_copy32", "wf_word_view", "wf_word_store_out", "wf_arg_ptr",
    "nl_sym_view_into", "nl_vci_box", "nl_vci_rebox", "nl_vci_copy32",
    "nl_cons_car_ptr", "nl_cons_cdr_ptr", "nl_vector_slot_ptr", "nl_record_slot_ptr",
    "nelisp_eval_call", "nelisp_eval_call_inner", "nelisp_eval_call_with_err",
}
NAMED_PREFIXES = ("nelisp-value-layout-", "nelisp-sexp--tag-",
                  "nelisp-sexp--offset-", "nelisp-sexp--slot-size",
                  "nelisp-sexp-layout-tag-", "heap-sexp-", "nelisp-eln-abi-")
TAG_SOURCE = re.compile(r"(?:^|[-_])(?:tag|kind|discr)(?:[0-9]+)?$")
SHORT_TAG = re.compile(r"(?:k[0-9]*|tg[0-9]*|ty[0-9]*)$")
WORD_SOURCE = re.compile(r"(?:^|[-_])(?:w|word|tagged)(?:[0-9]+)?$")
STATUS_SOURCE = re.compile(r"(?:^|[-_])(?:rc|status|sentinel|decline|miss|unbound|absent|exit)(?:[0-9]+)?$")
BOX_SOURCE = re.compile(r"(?:^|[-_])(?:out|box|view|sexp|slot|scratch)(?:[0-9]+)?$")
INTEGER = re.compile(r"[+-]?(?:[0-9]+|#[xX][0-9a-fA-F]+|#[oO][0-7]+|#[bB][01]+)$")
COMPARE = {"=", "/=", "<", ">", "<=", ">=", "eq", "eql"}
SLOT_ACCESS = re.compile(r"(?:heap-|ptr-|nelisp_ptr_)(?:read|write)[-_][us](?:8|16|32|64)$")
PROFILE_KEYS = {":nil", ":t", ":fixnum-mask", ":fixnum-tag", ":fixnum-shift",
                ":view", ":cons", ":string", ":vectorlike", ":symbol", ":float",
                ":exit", ":decline"}
ENCODING_EMITTER = re.compile(r"^nelisp-asm-.*(?:cmp|and|sar|asr|lsl|shr|shl|orr|test|sub|add).*imm")


def integer(token):
    if not INTEGER.fullmatch(token):
        return None
    digits = token.lstrip("+-")
    value = int("0" + digits[1:], 0) if digits.startswith("#") else int(digits)
    return -value if token.startswith("-") else value


def operand_name(operand):
    return operand[0] if isinstance(operand, list) and operand else operand


def classify(parts, owner):
    head, *args = parts
    if not isinstance(head, str):
        return
    atoms = [arg for arg in args if isinstance(arg, str)]
    numbers = {value for arg in atoms if (value := integer(arg)) is not None}
    operands = [operand_name(arg) for arg in args]
    names = {op for op in operands if isinstance(op, str)}
    named = any(op in HELPERS or op.startswith(NAMED_PREFIXES) for op in names)
    word = any(WORD_SOURCE.search(op) for op in names)
    tagged = any(TAG_SOURCE.search(op) or op in {"nl_val_tag", "sexp-tag"} for op in names)
    status = any(STATUS_SOURCE.search(op) for op in names)
    slot = any(BOX_SOURCE.search(op) for op in names)
    if head in HELPERS or head.startswith(NAMED_PREFIXES):
        yield "helper", "named"
    if any(atom.startswith(NAMED_PREFIXES) for atom in atoms) and head not in DEFINITIONS:
        yield "constant", "named"
    if owner == "nelisp-value-layout--profiles" and numbers and PROFILE_KEYS.intersection(atoms):
        yield "word-profile", "definition"
    if (head in PROFILE_KEYS or head == "defconst" and tagged) and numbers:
        yield "tag-definition", "literal"
    if head in {":lit", "lit", "imm", "i64-const", "i32-const"} and numbers & {0, 1, 2, 3, 4, 5, 6, 7}:
        yield "emitted-literal", "ambiguous"
    if owner == "nelisp-value-layout-word-kind" and head == "if" and numbers:
        yield "kind-result", "literal"
    if head == "extern-call" and args and isinstance(args[0], str) and args[0] in HELPERS:
        yield "extern-helper", "named"
    if head in COMPARE and numbers:
        if any(isinstance(arg, list) and len(arg) == 3 and arg[0] == "logand"
               and str(arg[2]) in {"1", "3", "7", "63"} for arg in args):
            yield "masked-tag-test", "ambiguous"
        if not tagged and any(SHORT_TAG.fullmatch(op) for op in names):
            if all(0 <= value <= 63 for value in numbers):
                yield "short-kind-test", "ambiguous"
        if tagged and min(numbers) >= 0 and max(numbers) <= 63:
            yield "object-kind", "literal"
        if status and numbers & {-1, 0, 1, 2, 9}:
            yield "status", "literal"
        if word and numbers & {0, 1, 2, 3, 7, 9, 48}:
            yield "word-constant", "literal"
        if not (tagged or status or word) and named and numbers & {0, 1, 2, 3, 7}:
            yield "helper-result-literal", "ambiguous"
    if head in {"logand", "logandc1", "logandc2", "logior", "logxor", "bit-and", "bit-or"}:
        if numbers & {-8, -4, -2, 1, 3, 7, 63, 255}:
            yield "mask-or-tag", "literal" if word or tagged else "ambiguous"
    if head in {"ash", "sar", "shl", "shr", "lsh"} and numbers & {-5, -3, -2, 2, 3, 5}:
        yield "shift", "literal" if word or tagged else "ambiguous"
    if head in {"+", "-", "*"} and numbers & {1, 2, 3, 4, 5, 6, 7, 8, 24, 32, 48}:
        if word or tagged:
            yield "word-arithmetic", "literal"
        elif slot and numbers & {24, 32}:
            yield "slot-arithmetic", "ambiguous"
    if head in {"alloc-bytes", "nl_alloc", "nelisp_alloc_bytes", "nl_arena_alloc",
                "nl_root_reserve", "make-stack-slot", "stack-alloc", "alloca"} and 32 in numbers:
        yield "32-byte-allocation", "ambiguous"
    if SLOT_ACCESS.fullmatch(head) and slot and numbers & {0, 8, 16, 24, 32}:
        yield "slot-field", "ambiguous"
    if head.startswith(("heap-write-", "ptr-write-", "nelisp_ptr_write_")) and status and numbers & {0, 1, 2}:
        yield "status-store", "ambiguous"
    if ENCODING_EMITTER.match(head) and numbers & {-8, -4, -2, 0, 1, 2, 3, 4, 5, 6, 7, 32, 63}:
        yield "machine-immediate", "ambiguous"
    if numbers & {-2305843009213693952, 2305843009213693951}:
        yield "fixnum-limit", "literal"


def sites(text):
    starts = [0, *(m.end() for m in re.finditer("\n", text))]
    stack = []
    for token, start, _ in tokens(text):
        if token in {"(", "["}:
            form = []
            if stack:
                stack[-1][1].append(form)
            stack.append((start, form))
        elif token in {")", "]"} and stack:
            pos, form = stack.pop()
            if not form:
                continue
            own_forms = [form, *(part for _, part in reversed(stack))]
            owner = next((parts[1] for parts in own_forms
                          if len(parts) > 1 and isinstance(parts[0], str)
                          and parts[0] in DEFINITIONS and isinstance(parts[1], str)),
                         "<top-level>")
            for family, mediation in classify(form, owner):
                line = bisect_right(starts, pos)
                yield owner, family, mediation, line, pos - starts[line - 1] + 1
        elif stack and token not in {"'", "`", ",", "@"}:
            stack[-1][1].append(token)


def paths():
    files = subprocess.check_output(
        ["git", "ls-files", "-z", "lisp", "src", "scripts", "packages"], cwd=ROOT)
    for name in files.decode().split("\0"):
        if name.endswith(".el") and "/test/" not in name and not name.endswith("-test.el"):
            yield name


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--counts", action="store_true")
    parser.add_argument("--check", type=Path, help="saved --counts TSV")
    args = parser.parse_args()
    counts = Counter()
    rows = []
    for name in sorted(paths()):
        for owner, family, mediation, line, column in sites((ROOT / name).read_text()):
            group = (name, owner, family, mediation)
            counts[group] += 1
            if not (args.counts or args.check):
                rows.append((name, line, column, owner, family, mediation))
    if args.check:
        saved = Counter()
        for row in args.check.read_text().splitlines()[1:]:
            *group, count = row.split("\t")
            saved[tuple(group)] = int(count)
        growth = [(group, n - saved[group]) for group, n in sorted(counts.items())
                  if group[-1] in {"literal", "ambiguous"} and n > saved[group]]
        for group, delta in growth:
            print(*group, f"+{delta}", sep="\t")
        return bool(growth)
    if args.counts:
        print("file\tdefinition\tfamily\tmediation\tcount")
        for group, count in sorted(counts.items()):
            print(*group, count, sep="\t")
    else:
        print("file\tline\tcolumn\tdefinition\tfamily\tmediation")
        for row in sorted(rows):
            print(*row, sep="\t")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
