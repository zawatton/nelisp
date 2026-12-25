#!/usr/bin/env python3
"""Summarize checked first-use OP timings from fresh process transcripts.

Example: --engine 'base=.lane-tmp/base{n}.log' --engine
'candidate=.lane-tmp/candidate{n}.log' --repetitions 5 --out .lane-tmp/cold.tsv
Each row needs fresh process samples. A numbered transcript may combine
separate probes; freshness, process launching and idle-CPU checks belong
to the runner. This reads first, never warm_med.
"""
import argparse
import csv
import math
import statistics
from pathlib import Path


def read(path):
    rows = {}
    lines = path.read_text().splitlines()
    if "OPS-END" not in lines or any(line.startswith("OPS-LOAD-ERR") for line in lines):
        raise ValueError(f"{path}: incomplete or failed process transcript")
    for line in lines:
        fields = line.split("\t")
        if fields[0] != "OP":
            continue
        name = fields[1]
        attrs = dict(field.split("=", 1) for field in fields[2:])
        first = float(attrs["first"])
        if (name in rows or int(attrs["n"]) < 1 or "ERR" in attrs
                or not math.isfinite(first) or first <= 0
                or attrs["sig"].startswith("SIGERR")):
            raise ValueError(f"{path}: invalid first-use row {name}")
        rows[name] = (first, attrs["sig"])
    if not rows:
        raise ValueError(f"{path}: no OP rows")
    return rows


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--engine", action="append", required=True,
                        help="LABEL=PATH with {n} for the process number; base first")
    parser.add_argument("--repetitions", type=int, default=5)
    parser.add_argument("--out", type=Path, required=True)
    parser.add_argument("--max-regression-pct", type=float)
    args = parser.parse_args()
    if args.repetitions < 1:
        parser.error("repetitions must be positive")
    runs = {}
    paths = set()
    for engine in args.engine:
        label, template = engine.split("=", 1)
        if not label or label in runs or "{n}" not in template:
            parser.error("expected unique LABEL=PATH containing {n}")
        samples = []
        for n in range(1, args.repetitions + 1):
            path = Path(template.format(n=n)).resolve()
            if path in paths:
                parser.error("each engine/sample needs a separate transcript")
            paths.add(path)
            samples.append(read(path))
        runs[label] = samples
    names = list(next(iter(runs.values()))[0])
    if any(set(sample) != set(names) for samples in runs.values() for sample in samples):
        raise ValueError("incomplete row set across fresh processes")
    results = []
    regressions = []
    for name in names:
        signatures = {sample[name][1] for samples in runs.values() for sample in samples}
        if len(signatures) != 1:
            raise ValueError(f"signature mismatch: {name}")
        values = {label: [sample[name][0] * 1000 for sample in samples]
                  for label, samples in runs.items()}
        medians = {label: statistics.median(times) for label, times in values.items()}
        base = next(iter(medians.values()))
        for label, median in medians.items():
            delta = 100 * (median / base - 1)
            results.append([name, label, f"{median:.3f}", f"{delta:+.3f}",
                            ",".join(f"{value:.3f}" for value in values[label]),
                            next(iter(signatures))])
            if args.max_regression_pct is not None and delta > args.max_regression_pct:
                regressions.append((name, label))
    with args.out.open("w") as output:
        writer = csv.writer(output, delimiter="\t", lineterminator="\n")
        writer.writerow(["row", "engine", "first_median_ms", "vs_base_pct", "samples_ms", "signature"])
        writer.writerows(results)
    print(f"cold-summary: rows={len(names)} transcripts={len(paths)} regressions={len(regressions)}")
    return bool(regressions)


if __name__ == "__main__":
    raise SystemExit(main())
