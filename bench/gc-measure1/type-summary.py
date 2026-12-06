#!/usr/bin/env python3
"""Fit paired mark and sweep increments from the type fixture's warm baseline."""

import argparse
import csv
import json
from pathlib import Path
from statistics import median

KINDS = ("cons", "string16", "string128", "string2048", "vector8", "vector64",
         "record", "hash", "symbol", "marker", "overlay")
OBJECTS_PER_SAMPLE = {"cons": 4, "interval": 2}


def phases(runtime, event):
    if runtime == "gnu":
        return event.get("mark_cpu_ns", event["mark_ns"]), event.get("sweep_cpu_ns", event["sweep_ns"])
    points = event.get("phases_cpu_ns", event["phases_ns"])
    pause = event.get("pause_cpu_ns", event["pause_ns"])
    return points["sweep"] - points["precise"], pause - points["sweep"]


def paired(prefix, runtime, kind):
    with prefix.with_suffix(".log").open() as stream:
        rows = [line.split() for line in stream if line.startswith("G0-TYPE ")]
    with prefix.with_suffix(".jsonl").open() as stream:
        events = [json.loads(line) for line in stream]
    if len(rows) != 3 or len(events) < 3:
        raise ValueError(f"Incomplete type receipt {prefix}")
    baseline, sample = events[-2:]
    mark0, sweep0 = phases(runtime, baseline)
    mark1, sweep1 = phases(runtime, sample)
    if runtime == "gnu":
        occupied = int(rows[-1][-1]) - int(rows[-2][-1])
    else:
        occupied = sample["sweep_live_bytes"] - baseline["sweep_live_bytes"]
    count = int(rows[-1][2]) * OBJECTS_PER_SAMPLE.get(kind, 1)
    return count, occupied, mark1 - mark0, sweep1 - sweep0


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("directory", type=Path)
    parser.add_argument("--prefix", default="type")
    parser.add_argument("--samples", type=int, default=3)
    parser.add_argument("--csv", type=argparse.FileType("w"))
    args = parser.parse_args()
    writer = csv.writer(args.csv) if args.csv else None
    if writer:
        writer.writerow(("kind", "runtime", "retained", "sample", "objects",
                         "retained_bytes_delta", "mark_ns_delta", "sweep_ns_delta"))
    print("| Type | Runtime | B/object | Mark ns/object | Sweep ns/object | Mark ms/MiB | Sweep ms/MiB |")
    print("|---|---|---:|---:|---:|---:|---:|")
    for kind in KINDS:
        for runtime in ("nelisp", "gnu"):
            arms = []
            for keep in (1, 0):
                samples = []
                for number in range(1, args.samples + 1):
                    prefix = args.directory / f"{args.prefix}-{kind}-{runtime}-{keep}-{number}"
                    values = paired(prefix, runtime, kind)
                    samples.append(values)
                    if writer:
                        writer.writerow((kind, runtime, keep, number, *values))
                arms.append([median(values) for values in zip(*samples, strict=True)])
            (count, live_bytes, mark, _), (_, _, _, sweep) = arms
            if live_bytes <= 0:
                raise ValueError(f"Invalid retained-byte denominator: {kind} {runtime}")
            print(f"| {kind} | {runtime} | {live_bytes/count:.1f} | {mark/count:.1f} | "
                  f"{sweep/count:.1f} | {mark/live_bytes*1.048576:.2f} | {sweep/live_bytes*1.048576:.2f} |")


if __name__ == "__main__":
    main()
