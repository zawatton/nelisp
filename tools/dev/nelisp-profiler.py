#!/usr/bin/env python3
"""Render a NeLisp activation profile or collect and render a whole run."""

import argparse
import csv
import io
import os
import re
import struct
import subprocess
import tempfile
from pathlib import Path

TIERS = ("tree", "fx", "bytecode", "native", "subr")
HEADERS = {b"NLPROF01": struct.Struct("<8s4Q"), b"NLPROF02": struct.Struct("<8s6Q")}
FUNCTIONS = 16384
EDGES = 131072
FUNCTION_SIZE = 256
EDGE_SIZE = 32


def read_profile(path):
    data = path.read_bytes()
    header = HEADERS.get(data[:8])
    if header is None or len(data) != header.size + FUNCTIONS * FUNCTION_SIZE + EDGES * EDGE_SIZE:
        raise ValueError(f"{path}: incomplete or incompatible profile")
    _, dropped_calls, dropped_edges, accounting_ns, elapsed_ns, *details = header.unpack_from(data)
    clock_floor_ns, recovered_frames = details or (0, 0)
    names = {0: "[root]", 1: "[unattributed]"}
    functions = []
    for index in range(FUNCTIONS):
        offset = header.size + index * FUNCTION_SIZE
        length, calls, self_ns, inclusive_ns, *tiers = struct.unpack_from("<9Q", data, offset)
        if not length and (index or not calls):
            continue
        if length > FUNCTION_SIZE - 72:
            raise ValueError(f"{path}: invalid name length at function {index}")
        name = (data[offset + 72 : offset + 72 + length].decode("utf-8", "backslashreplace")
                if index else names[1])
        names[index + 1] = name
        functions.append((name, calls, self_ns, inclusive_ns, tiers))

    edges = []
    edge_start = header.size + FUNCTIONS * FUNCTION_SIZE
    for index in range(EDGES):
        key, calls, inclusive_ns = struct.unpack_from("<3Q", data, edge_start + index * EDGE_SIZE)
        if key:
            caller, callee = divmod(key, 32768)
            edges.append((names[caller], names[callee], calls, inclusive_ns))
    return functions, edges, dropped_calls, dropped_edges, accounting_ns, elapsed_ns, clock_floor_ns, recovered_frames


def row_names():
    root = Path(__file__).resolve().parents[2]
    result = set()
    for path in (root / "lisp").glob("nelisp-fxir-native*data.el"):
        result.update(re.findall(r"^\s*(?:'\()?\(([^\s()]+)\s+\d+\s+\d+\s+\(",
                                 path.read_text(encoding="utf-8"), re.MULTILINE))
    return result


def tsv(rows):
    output = io.StringIO()
    writer = csv.writer(output, delimiter="\t", lineterminator="\n")
    writer.writerows(rows)
    return output.getvalue()


def render(raw, report):
    functions, edges, dropped_calls, dropped_edges, accounting_ns, elapsed_ns, clock_floor_ns, recovered_frames = read_profile(raw)
    available_rows = row_names()
    rows = []
    for name, calls, self_ns, inclusive_ns, tiers in functions:
        dominant = TIERS[max(range(len(TIERS)), key=tiers.__getitem__)]
        has_row = name in available_rows or tiers[3] != 0
        native_row = "n/a" if name == "[unattributed]" else ("yes" if has_row else "no")
        rows.append((name, calls, self_ns, inclusive_ns, dominant, native_row, *tiers))
    by_self = sorted(rows, key=lambda row: (-row[2], row[0]))
    by_inclusive = sorted(rows, key=lambda row: (-row[3], row[0]))
    edges.sort(key=lambda row: (-row[3], row[0], row[1]))

    function_header = ("function", "calls", "self_ns", "inclusive_ns", "dominant_tier", "native_row")
    edge_header = ("caller", "callee", "calls", "inclusive_ns")
    # Anonymous FX/native closures have no stable symbol identity. Show the
    # recorded caller context without inventing a callee name or assigning
    # inclusive edge time to that caller's self bucket. Do not truncate this
    # view with the general top-edge list: short unnamed edges matter too.
    unnamed_contexts = [edge for edge in edges
                        if edge[1] == "[unattributed]"]
    report.write_text(
        f"NeLisp profile (monotonic wall time)\n"
        f"Session wall time: {elapsed_ns} ns; measured accounting windows: {accounting_ns} ns\n"
        f"Clock correction: {clock_floor_ns} ns per timed segment\n"
        f"Unattributed calls: {dropped_calls}; dropped edges: {dropped_edges}; "
        f"recovered activations: {recovered_frames}\n\n"
        "Top 200 functions by self time\n"
        + tsv([function_header, *(row[:6] for row in by_self[:200])])
        + "\nTop 200 functions by inclusive time\n"
        + tsv([function_header, *(row[:6] for row in by_inclusive[:200])])
        + "\nTop 300 edges by inclusive time\n"
        + tsv([edge_header, *edges[:300]])
        + "\nUnattributed activations by caller (inclusive edges; overlapping)\n"
        + tsv([edge_header, *unnamed_contexts]),
        encoding="utf-8",
    )
    # One rectangular table, with a record type column. Keep tier breakdowns
    # so callers can compute their own dominant tier.
    header = ("kind", "function", "caller", "calls", "self_ns", "inclusive_ns",
              "dominant_tier", "native_row", *(tier + "_self_ns" for tier in TIERS))
    function_records = (("function", row[0], "", *row[1:]) for row in by_self)
    edge_records = (("edge", callee, caller, calls, "", elapsed, *("",) * 7)
                    for caller, callee, calls, elapsed in edges)
    Path(str(report) + ".tsv").write_text(
        tsv([header, *function_records, *edge_records]), encoding="utf-8")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    commands = parser.add_subparsers(dest="mode", required=True)
    convert = commands.add_parser("render")
    convert.add_argument("snapshot", type=Path)
    convert.add_argument("report", type=Path)
    run = commands.add_parser("run")
    run.add_argument("report", type=Path)
    run.add_argument("command", nargs=argparse.REMAINDER)
    args = parser.parse_args()
    if args.mode == "render":
        render(args.snapshot, args.report)
        return 0
    command = args.command
    if command[:1] == ["--"]:
        command = command[1:]
    if not command:
        parser.error("run requires a NeLisp command")
    with tempfile.TemporaryDirectory(prefix="nelisp-profiler-") as tmp:
        snap = Path(tmp) / "profile"
        invocation = subprocess.run(command, env={**os.environ, "NELISP_PROFILE": str(snap)})
        if snap.exists():
            render(snap, args.report)
        else:
            parser.error("the process did not produce a profiler snapshot")
        return invocation.returncode


if __name__ == "__main__":
    raise SystemExit(main())
