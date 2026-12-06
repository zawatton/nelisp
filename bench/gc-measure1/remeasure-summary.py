#!/usr/bin/env python3
"""Summarize a pinned r58 campaign and retain the individual pause observations."""

import argparse
import csv
import json
import re
from pathlib import Path
from statistics import median

ROLES = ("base", "mark-sweep", "combined", "gnu")
PAUSE_SOURCE = {
    "floor": "first explicit collection",
    "floor-loaded": "explicit collection after Org and Evil",
    "cons6m": "automatic collections during the loop",
    "heap-1536-2560": "explicit collection of 1536 MiB live and 2560 MiB dead",
    "heap-3072-1024": "explicit collection of 3072 MiB live and 1024 MiB dead",
    "idle-replay": "explicit collection at synthetic idle",
    "idle-replay-warm": "following explicit collection",
}


def sample_pauses(prefix, workload, engine):
    output = prefix.with_suffix(".log").read_text()
    if workload.startswith("floor"):
        return [(workload, float(re.search(r"G0-FLOOR 1 ([0-9.]+)", output)[1]) * 1000)]
    if workload == "cons6m":
        count = int(re.search(r"collections=(\d+)", output)[1])
        events = [json.loads(line) for line in prefix.with_suffix(".jsonl").read_text().splitlines()]
        if len(events) < count:
            raise ValueError(f"{prefix} recorded {len(events)} of {count} collections")
        events = events[-count:] if count else []
        return [
            (workload, (event["mark_ns"] + event["sweep_ns"]
                        if engine == "gnu" else event["pause_ns"]) / 1e6)
            for event in events
        ]
    pauses = [float(value) * 1000 for value in re.findall(r"gc_seconds=([0-9.]+)", output)
              if value]
    if workload == "idle-replay":
        if len(pauses) != 3:
            raise ValueError(f"{prefix} is missing a collection or the pre-idle counter")
        return [(workload, pauses[1]), ("idle-replay-warm", pauses[2])]
    if len(pauses) != 1:
        raise ValueError(f"{prefix} is missing its explicit collection")
    return [(workload, pauses[0])]


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("campaign", type=Path)
    parser.add_argument("output", type=Path)
    args = parser.parse_args()

    observations = {}
    failures = []
    with (args.campaign / "receipts.csv").open() as receipts_file, args.output.open("w") as output_file:
        writer = csv.writer(output_file, lineterminator="\n")
        writer.writerow(("workload", "engine", "repeat", "collection", "pause_ms"))
        for workload, engine, repeat, status in csv.reader(receipts_file):
            if status != "0":
                failures.append(f"{workload}/{engine}/{repeat} (exit {status})")
                continue
            prefix = args.campaign / f"{workload}-{engine}-{repeat}"
            for index, (kind, pause_ms) in enumerate(sample_pauses(prefix, workload, engine), 1):
                observations.setdefault((kind, engine), []).append(pause_ms)
                writer.writerow((kind, engine, repeat, index, f"{pause_ms:.6f}"))

    print("| Workload | r58 | Mark/sweep | Combined | GNU |")
    print("|---|---:|---:|---:|---:|")
    for workload, description in PAUSE_SOURCE.items():
        cells = []
        for engine in ROLES:
            values = observations.get((workload, engine), [])
            cells.append(f"{median(values):.2f} / {max(values):.2f} ({len(values)})"
                         if values else "—")
        print(f"| {description} | " + " | ".join(cells) + " |")
    if failures:
        print("\nFailed samples")
        print("\n".join(f"- {failed}" for failed in failures))


if __name__ == "__main__":
    main()
