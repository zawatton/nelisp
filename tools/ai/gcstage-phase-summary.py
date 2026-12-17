#!/usr/bin/env python3
"""Summarize gcstage0 entry/return probes: DIRECTORY [nl,gnu] [--markdown].

Expect fresh/gcl-RUNTIME-{1,2,3}.{log,probe}; write phases.json only after
all samples validate. PHASE times are exclusive, as emitted by gcstage0's
probe, except that nested weak marking intentionally remains in weak.
No private lane checkout or third-party module is needed.
"""
import argparse
import json
import math
from pathlib import Path
import re
import statistics
import sys


def sample(directory, kind, runtime, trial):
    label = 1 if kind == "fresh" else 2
    key = f"{kind}-{runtime}-{trial}"
    log = (directory / (key + ".log")).read_text()
    if log.count("CENSUS-COMPLETE") != 1:
        raise ValueError(f"{key}: missing/duplicate completion marker")
    explicit = re.findall(rf"^EXPLICIT {label} ([\d.]+) (\d+) ([\d.]+)$", log, re.M)
    if len(explicit) != 1 or int(explicit[0][1]) != 1:
        raise ValueError(f"{key}: expected exactly one explicit collection")
    rows = {}
    for line in (directory / (key + ".probe")).read_text().splitlines():
        f = line.split()
        if not f or f[0] not in ("GC", "PHASE"):
            continue
        ident = (int(f[1]), int(f[2]))
        if f[0] == "GC":
            if ident in rows:
                raise ValueError(f"{key}: duplicate GC row")
            rows[ident] = {"total": float(f[3]), "phase": {}}
        else:
            phases = rows[ident]["phase"]
            if f[3] in phases or int(f[4]) <= 0:
                raise ValueError(f"{key}: duplicate/empty phase {f[3]}")
            phases[f[3]] = float(f[5])
    selected = [r for (tag, _), r in rows.items() if tag == label]
    if len(selected) != 1:
        raise ValueError(f"{key}: expected exactly one probe collection")
    row = selected[0]
    total, p = row["total"], row["phase"]
    if (not math.isfinite(total) or total <= 0 or
            any(not math.isfinite(x) or x < 0 for x in p.values())):
        raise ValueError(f"{key}: non-finite/negative timing")
    wall, elapsed = float(explicit[0][0]), float(explicit[0][2])
    if not all(math.isfinite(x) and x > 0 for x in (wall, elapsed)):
        raise ValueError(f"{key}: invalid explicit timing")
    if abs(total - elapsed) >= max(10, total * .1):
        raise ValueError(f"{key}: probe/explicit GC time mismatch")
    if runtime == "gnu":
        result = dict(mark=p["visit_static_gc_roots"],
                      weak=p["mark_and_sweep_weak_table_contents"],
                      index=0, fill_boot=0, generic=p["sweep_vectors"],
                      cons=p["sweep_conses"], strings=p["sweep_strings"])
        result["other"] = total - sum(result.values())
        result["boot_metadata"] = 0
    else:
        result = dict(weak=p["nl_gc_weak_finish"] + sum(
                          value for name, value in p.items()
                          if name.startswith("nl_gc_weak_") and name != "nl_gc_weak_finish"),
                      index=p["nl_gc_index_prepare"] + p.get("nl_gc_index_fill", 0),
                      fill_boot=p["nl_gc_index_fill_boot"],
                      generic=p["nl_gc_sweep_merge_chunks"],
                      cons=p["nl_sweep_conses"], strings=p["nl_sweep_strings"])
        result["other"] = sum(p.values()) - sum(result.values())
        result["mark"] = total - sum(p.values())
        result["boot_metadata"] = p["nl_boot_build"]
    if (result["mark"] <= 0 or result["weak"] <= 0 or
            any(x < -0.001 for x in result.values())):
        raise ValueError(f"{key}: invalid phase partition")
    return dict(total=total, wall=wall, **result)


def summarize(directory, runtimes):
    if not runtimes or len(set(runtimes)) != len(runtimes):
        raise ValueError("expected unique runtime labels")
    out = {}
    for kind in ("fresh", "gcl"):
        for runtime in runtimes:
            samples = [sample(directory, kind, runtime, i) for i in range(1, 4)]
            out[f"{kind}-{runtime}"] = dict(
                median={k: statistics.median(s[k] for s in samples) for k in samples[0]},
                samples=samples)
    return out


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("directory", type=Path)
    parser.add_argument("runtimes", nargs="?", default="nl,gnu")
    parser.add_argument("--markdown", action="store_true")
    args = parser.parse_args()
    try:
        out = summarize(args.directory, args.runtimes.split(","))
    except (OSError, ValueError, KeyError, IndexError) as e:
        print(f"gcstage-phase-summary: FAIL: {e}", file=sys.stderr)
        return 1
    (args.directory / "phases.json").write_text(json.dumps(out, indent=2) + "\n")
    if args.markdown:
        keys = "mark weak index fill_boot generic cons strings other total".split()
        print("| State/runtime | " + " | ".join(keys) + " |")
        print("| --- | " + " | ".join(["---:"] * len(keys)) + " |")
        for name, data in out.items():
            print("| " + name + " | " + " | ".join(f"{data['median'][k]:.3f}" for k in keys) + " |")
    else:
        print(json.dumps({k: {n: round(x, 3) for n, x in v["median"].items()}
                          for k, v in out.items()}, indent=2))
    print(f"checked={sum(len(v['samples']) for v in out.values())} findings=0")
    return 0


if __name__ == "__main__":
    sys.exit(main())
