#!/usr/bin/env python3
"""Reduce synscen4 Callgrind pairs; reuse the existing symbol/source resolver.

Usage: python3 bench/census/synscen4.py target/synscen4 > .../sites.tsv
No symbol map is generated. Inputs must disable Callgrind string/pos compression.
"""
import importlib.util
from collections import Counter
from pathlib import Path
import re
import sys

ROOT = Path(__file__).resolve().parents[2]
spec = importlib.util.spec_from_file_location("delta", ROOT / "bench/custom-rows/profile-delta.py")
delta = importlib.util.module_from_spec(spec)
spec.loader.exec_module(delta)
symbols = delta.native_symbols(ROOT / "target/nelisp", ROOT)
sources = {name: (source, line) for name, source, line in symbols.values()}
# nc_ID is the existing compiler ABI, not a new map format or writer.
owners = {}
for line in (ROOT / "lisp/nelisp-fxir-native-data.el").read_text().splitlines():
    row = re.match(r"\s*\(([^\s()]+) (\d+) \d+ \(", line)
    if row:
        owners[row[2]] = row[1]


def resolve(fn, native=True):
    fn = fn.split("'", 1)[0]
    if native and fn.startswith("0x"):
        fn = symbols.get("0x" + fn[2:].zfill(16), (fn, "?", 0))[0]
    match = re.fullmatch(r"nc_(?:d_)?(\d+)", fn)
    owner = owners.get(match[1], "unresolved FX") if match else fn
    source, line = sources.get(fn.replace("nc_d_", "nc_"), ("?", 0))
    if fn.startswith("nl_apply_builtin_frame_leaf_"):
        source, line = "scripts/nelisp-standalone-build.el", 60985
        # Same-build --sid lookup: static builtin 246 is aref.
        if fn == "nl_apply_builtin_frame_leaf_246_w":
            owner += " (aref)"
    return fn, owner, f"{source}:{line}"


def group(name, owner):
    s = name + " " + owner
    if "nlre" in s or "m5_rx" in s or re.search(r"\b(?:re_|regex|search_buffer)", s):
        return "regexp"
    if any(x in s for x in ("text-property", "property-change", "text_properties", "text_property", "interval", "property_range")) and "parse-interval" not in s:
        return "text properties"
    if any(x in s for x in ("buffer-string", "gb_substring", "buffer_string", "tcache")):
        return "buffer text snapshot"
    if any(x in s for x in ("parse-ascii", "parse-interval", "parse-partial", "scan_lists", "scan_sexps", "forw_comment", "back_comment", "skip_chars", "skip-syntax", "skip_syntax")):
        return "scanner loops"
    if any(x in s for x in ("syntax-table", "char-table", "char_table", "syntax_table", "syntax-class", "syntax_property", "char_syntax")):
        return "syntax-table lookup"
    if any(x in s for x in ("insert", "delete", "marker", "gb_shift", "gb_move", "gb_copy")):
        return "edits"
    if any(x in s for x in ("string", "aref", "str_", "strptr", "strlen", "str8", "str64", "gb_mcopy", "gb_c2b", "gb_b2c", "gb_ascii")):
        return "string/aref"
    if "bytecode" in s or "byte_code" in s:
        return "bytecode VM"
    return "other"


def read(path):
    costs, calls, inclusive = Counter(), Counter(), Counter()
    fn = target = "?"
    arc = False
    native = path.name.startswith("nelisp-")
    for line in path.read_text().splitlines():
        if line.startswith("fn="):
            fn = resolve(line[3:], native)[0]
        elif line.startswith("cfn="):
            target = resolve(line[4:], native)[0]
        elif line.startswith("calls="):
            calls[target] += int(line[6:].split()[0])
            arc = True
        elif re.match(r"^\d+ \d+$", line):
            value = int(line.split()[1])
            if arc:
                inclusive[target] += value
            else:
                costs[fn] += value
            arc = False
    return costs, calls, inclusive


directory = Path(sys.argv[1])
print("runtime\trow\tgroup\tsymbol\towner\tsource\tnet_self_Ir\tnet_calls\tnet_inclusive_edge_Ir")
for engine in ("nelisp", "gnu"):
    for row in ("uc", "in"):
        control, active = (read(directory / f"{engine}-{row}-{n}") for n in (0, 1))
        for fn in sorted(active[0].keys() | control[0].keys(),
                         key=lambda f: active[0][f] - control[0][f], reverse=True):
            cost = active[0][fn] - control[0][fn]
            if not cost and active[1][fn] == control[1][fn]:
                continue
            _, owner, source = resolve(fn, engine == "nelisp")
            if engine == "gnu":
                source = "GNU 31.1 (Callgrind line tables)"
            print(engine, row, group(fn, owner), fn, owner, source, cost,
                  active[1][fn] - control[1][fn],
                  active[2][fn] - control[2][fn], sep="\t")
