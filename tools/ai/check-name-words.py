#!/usr/bin/env python3
"""Check symbol names spelled as integer words in native leaves.

A leaf names a Lisp symbol by writing its bytes with `ptr-write-u64' and
passing the length to `nl_smd_word', `nl_buf_delegate' or `nl_directcall_prepare'.
A wrong word gives another symbol without any error, so decode every such block:
the length must fit and the name must occur as a symbol in the sources.

usage, from the repository root: check-name-words.py [FILE...]   exit 1 on a mismatch
"""
import glob
import re
import sys

FILES = ["lisp/nelisp-cc-fx-call-primitives.el", "scripts/nelisp-standalone-build.el"]
WORD = re.compile(r"\(ptr-write-u64 name (\d+) (?:0 )?(\d+)\)")
ALLOC = re.compile(r"\(name \(alloc-bytes \d+ \d+\)\)")
LEN = re.compile(r"(?:nl_smd_word name|env name|\bname) (\d+)\)")

TOKENS = set()


def tokens():
    if not TOKENS:
        for pat in ("lisp/*.el", "scripts/*.el", "packages/*/src/*.el"):
            for f in glob.glob(pat):
                if "native-data" not in f:
                    TOKENS.update(re.split(r"[\s()\"'`,;\[\]]+", open(f, encoding="utf-8", errors="replace").read()))
    return TOKENS


def check(path):
    text = open(path, encoding="utf-8").read()
    bad = seen = unknown = 0
    starts = [m.start() for m in ALLOC.finditer(text)]
    for i, at in enumerate(starts):
        end = min(starts[i + 1] if i + 1 < len(starts) else len(text), at + 1500)
        stop = text.find("(defun ", at)
        if stop != -1:
            end = min(end, stop)
        body = text[at:end]
        words = {}
        for off, val in WORD.findall(body):
            words.setdefault(int(off), int(val))
        if not words or 0 not in words:
            continue
        raw = b"".join(words.get(o, 0).to_bytes(8, "little")
                       for o in range(0, max(words) + 8, 8))
        name = raw.rstrip(b"\0")
        if len(name) < 2 or any(b < 32 for b in name):
            continue
        line = text.count("\n", 0, at) + 1
        try:
            shown = name.decode("ascii")
        except UnicodeDecodeError:
            shown = repr(name)
        seen += 1
        length = LEN.search(body)
        if length and int(length[1]) != len(name):
            print(f"{path}:{line}: `{shown}' has {len(name)} bytes, length says {length[1]}")
            bad += 1
            continue
        if not re.fullmatch(r"[^\s()\"';`,]+", shown) or shown in tokens():
            continue
        unknown += 1
        print(f"{path}:{line}: `{shown}' occurs nowhere in the sources")
    print(f"{path}: {seen} names, {bad} wrong lengths, {unknown} unknown")
    return bad + unknown


sys.exit(1 if sum(check(p) for p in (sys.argv[1:] or FILES)) else 0)
