#!/usr/bin/env python3
"""Summarize G0 runtime logs and export per-collection evidence."""

import argparse
import csv
import json
import math
import statistics
import sys
from pathlib import Path


def percentile(values, fraction):
    return sorted(values)[math.ceil(len(values) * fraction) - 1]


def load_run(prefix):
    rows = Path(f"{prefix}.log").read_text().splitlines()
    end, = (line.split() for line in rows if line.startswith("G0-END "))
    _, name, start, stop, count, elapsed, *result = end
    start, stop, count = int(start), int(stop), int(count)
    trace_file = Path(f"{prefix}.jsonl")
    events = None
    if trace_file.exists():
        with trace_file.open() as stream:
            events = [event for line in stream
                      if start <= (event := json.loads(line))["start_ns"]
                      and event["end_ns"] <= stop]
        if len(events) != count:
            raise ValueError(f"{prefix}: native count {count} disagrees with trace {len(events)}")
    return name, (stop - start) / 1e9, count, float(elapsed), " ".join(result), events


def phases(event):
    times = event["phases_ns"]
    sweep = times["sweep"]
    precise = times.get("precise", sweep)
    roots = times.get("conservative_scan")
    drain = times.get("conservative_scan_end")
    return {
        "index_ns": precise,
        "precise_ns": (roots if roots is not None else sweep) - precise,
        "conservative_scan_ns": drain - roots if roots is not None and drain is not None else 0,
        "remaining_mark_ns": sweep - (drain if drain is not None else roots)
        if roots is not None else 0,
        "sweep_ns": event["pause_ns"] - sweep,
        "arena_sweep_ns": times.get("arena_sweep_end", 0) - times.get("arena_sweep", 0),
        "image_bitmap_clear_ns": times.get("image_bitmap_clear_end", 0)
        - times.get("image_bitmap_clear", 0),
    }


def summarize(prefix, writer):
    name, wall, count, elapsed, result, events = load_run(prefix)
    print(f"{prefix} {name} wall={wall:.6f}s n={count} gc={elapsed:.6f}s "
          f"gc_share={100 * elapsed / wall:.2f}% result={result}")
    if not events:
        return
    pauses = [event["pause_ns"] / 1e6 for event in events]
    print(f"  trace pauses median={statistics.median(pauses):.3f}ms "
          f"p95={percentile(pauses, .95):.3f}ms max={max(pauses):.3f}ms "
          f">16ms={sum(value > 16 for value in pauses)}")
    split = [phases(event) for event in events]
    print("  phase totals (ms): " + " ".join(
        f"{key}={sum(row[key] for row in split) / 1e6:.3f}" for key in split[0]))
    totals = {}
    for event, phase in zip(events, split, strict=True):
        before, after = event["before"], event["after"]
        if writer:
            writer.writerow({
                "run": prefix.name, "row": name, "collection": event["number"],
                "pause_ns": event["pause_ns"], **phase,
                "arena_span_before": before["span"], "arena_span_after": after["span"],
                "arena_reserved_before": before["reserved"],
                "arena_reserved_after": after["reserved"],
                "mutable_occupied_before": occupied(before), "mutable_occupied_after": occupied(after),
                "sweep_live_bytes": event["sweep_live_bytes"],
                "image_bytes": event.get("image", {}).get("bytes", ""),
                "image_objects": event.get("image", {}).get("objects", ""),
                "image_marked_objects": event.get("image", {}).get("marked_objects", ""),
                "logical_debt": event["logical_debt"], "previous_live": event["previous_live"],
                "limit": event["limit"],
                "cohorts": json.dumps(event.get("cohorts", {}), separators=(",", ":")),
            })
        for kind, cohort in event.get("cohorts", {}).items():
            dst = totals.setdefault(kind, {})
            for key, value in cohort.items():
                dst[key] = dst.get(key, 0) + value
    for kind, cohort in totals.items():
        print(f"  {kind} cohort: {cohort}")


def occupied(snapshot):
    return sum(item["occupied"] for item in snapshot["occupied"].values()) if "occupied" in snapshot else ""


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--csv", type=argparse.FileType("w"))
    parser.add_argument("prefix", nargs="+", type=Path)
    args = parser.parse_args()
    fields = ("run", "row", "collection", "pause_ns", "index_ns", "precise_ns",
              "conservative_scan_ns", "remaining_mark_ns", "sweep_ns", "arena_sweep_ns",
              "image_bitmap_clear_ns", "arena_span_before",
              "arena_span_after", "arena_reserved_before", "arena_reserved_after",
              "mutable_occupied_before", "mutable_occupied_after", "sweep_live_bytes", "image_bytes",
              "image_objects", "image_marked_objects", "logical_debt", "previous_live",
              "limit", "cohorts")
    writer = csv.DictWriter(args.csv, fields) if args.csv else None
    if writer:
        writer.writeheader()
    for prefix in args.prefix:
        summarize(prefix, writer)


if __name__ == "__main__":
    sys.exit(main())
