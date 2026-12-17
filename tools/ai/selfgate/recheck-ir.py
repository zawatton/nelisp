#!/usr/bin/env python3
"""Compare two dumps with lane-selfgate's single-row Ir measurement.

Each output directory is immutable to this runner: an existing directory is
rejected, so starting another comparison cannot rewrite a running driver.
"""

import argparse
import csv
import hashlib
import json
import os
from pathlib import Path
import re
import subprocess


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--pin", type=Path, required=True)
    parser.add_argument("--candidate", type=Path,
                        default=Path(__file__).resolve().parents[3])
    parser.add_argument("--rows-file", type=Path, required=True)
    parser.add_argument("--out", type=Path, required=True)
    parser.add_argument("--cpu", type=int, required=True)
    parser.add_argument("--repeats", type=int, default=2,
                        help="alternating pairs; use one for a diagnostic profile")
    parser.add_argument("--profile", action="store_true")
    parser.add_argument("--plan", action="store_true")
    args = parser.parse_args()
    if args.repeats < 1:
        parser.error("--repeats must be positive")
    if args.cpu < 0:
        parser.error("--cpu must be nonnegative")
    root, pin, out = (p.resolve() for p in
                      (args.candidate, args.pin, args.out))
    if not out.is_relative_to(root / ".lane-tmp"):
        parser.error("--out must be inside the candidate's .lane-tmp")
    if out.exists():
        parser.error("--out already exists; use a fresh comparison directory")
    rows = list(dict.fromkeys(args.rows_file.read_text().split()))
    if not rows:
        parser.error("the row list is empty")
    baseline = {}
    for line in (root / "tools/ai/selfgate/ir-baseline.tsv").read_text().splitlines():
        if line and not line.startswith("#"):
            name, n, _, *policy = line.split("\t")
            baseline[name] = (int(n), policy[0] if policy else "")
    unsupported = set(rows) - baseline.keys() | (set(rows) & {"cdv", "cdr", "cdf", "cdl", "sk", "bcm"})
    if unsupported:
        parser.error("unknown rows or fixtures not supported here: " + ", ".join(sorted(unsupported)))
    for tree in (root, pin):
        for name in ("target/nelisp", "build/nemacs-runtime.dump"):
            if not (tree / name).is_file():
                parser.error(f"missing artifact: {tree / name}")
        if any(c in str(tree) for c in ('"', "\\", "\n")):
            parser.error("artifact paths must not contain quotes, backslashes or newlines")
    shared_runner = root / "tools/ai/selfgate/measure-ir.sh"
    source_path = shared_runner if shared_runner.is_file() else root / "tools/ai/lane-selfgate.sh"
    source = source_path.read_text()
    start = "build_child_env()" if shared_runner.is_file() else "ir_window()"
    canonical = source[source.index(start):source.index("# Row sk loads")]
    process_count = sum((2 if shared_runner.is_file() and not args.profile
                        and r != "vcd" else 1) if baseline[r][1] == "window" else 2
                        for r in rows) * 2 * args.repeats
    print(f"{len(rows)} rows, {args.repeats} runs per engine, {process_count} measured processes, CPU {args.cpu}", flush=True)
    if args.plan:
        return
    out.mkdir(parents=True)
    # Keep argv lengths equal as well as environment lengths. GC rows can
    # otherwise see a different heap layout merely from the dump pathname.
    (out / "engines").mkdir()
    launch = {}
    for label, tree in (("pin", pin), ("new", root)):
        alias = out / "engines" / label
        alias.symlink_to(tree, target_is_directory=True)
        assert alias.resolve() == tree
        launch[label] = alias
    assert len(str(launch["pin"])) == len(str(launch["new"]))
    home = root / ".lane-tmp/home"
    home.mkdir(exist_ok=True)
    window = root / ".lane-tmp/ir-recheck-window.el"
    window_text = "(selfgate-run)\n"
    if window.exists() and window.read_text() != window_text:
        parser.error(f"unexpected contents in shared interval file: {window}")
    window.write_text(window_text)
    # Use identical environment values and interval paths for both engines.
    # Only the ldsw row needs an engine-specific directory (equal-length tags).
    fixtures = out / "fixtures"
    dfr = fixtures / "dfr"
    dfr.mkdir(parents=True)
    if "dfr" in rows:
        for i in range(300):
            (dfr / f"file-{i:03d}.{'elc' if i % 2 else 'el'}").touch()
    functions = canonical.replace('export PCF_INTERVALS="$work/ir-window.el"',
                                  'export PCF_INTERVALS="$common_window"')
    functions = functions.replace('"TMPDIR=$work"', '"TMPDIR=$common_tmp"')
    functions = functions.replace('PCF_INTERVALS="$work/ir-window.el"',
                                  'PCF_INTERVALS="$common_window"')
    functions = functions.replace("target/nelisp", '"$engine/target/nelisp"')
    functions = functions.replace("build/nemacs-runtime.dump", '"$engine/build/nemacs-runtime.dump"')
    if args.profile:
        functions = functions.replace("--callgrind-out-file=/dev/null",
                                      '--callgrind-out-file="$work/profile-$1-$2"')
    driver = out / "once.sh"
    driver.write_text('''#!/bin/bash
set -euo pipefail
engine=$1; row=$2; n=$3; policy=$4; work=$5; cpus=$6; common_window=$7; common_tmp=$8
ulimit -v 8388608
emacs=emacs-31.1
''' + functions + '\nir_once "$row" "$n" "$policy"\n')
    metadata = {"cpu": args.cpu, "rows": rows,
                "home": str(home), "tmpdir": str(root / ".lane-tmp/tmp"),
                "interval_file": str(window),
                "launch": {k: str(v) for k, v in launch.items()},
                "source": str(source_path.relative_to(root)),
                "repeats": args.repeats, "profile": args.profile,
                "canonical_sha256": hashlib.sha256(canonical.encode()).hexdigest(),
                "artifacts": {}}
    for label, tree in (("pin", pin), ("new", root)):
        metadata["artifacts"][label] = {
            name: hashlib.sha256((tree / name).read_bytes()).hexdigest()
            for name in ("target/nelisp", "build/nemacs-runtime.dump")}
    (out / "metadata.json").write_text(json.dumps(metadata, indent=2) + "\n")
    env = dict(os.environ, HOME=str(home), LC_ALL="C", SELFGATE_DFRDIR=str(dfr),
               TMPDIR=metadata["tmpdir"])
    Path(env["TMPDIR"]).mkdir(parents=True, exist_ok=True)
    if args.profile:
        env["SELFGATE_IR_BACKEND"] = "callgrind"
    env.pop("SELFGATE_LDSWDIR", None)
    errors = False
    with (out / "results.tsv").open("w", buffering=1) as result:
        writer = csv.writer(result, delimiter="\t", lineterminator="\n")
        writer.writerow(("row", *(f"pin{i+1}" for i in range(args.repeats)),
                         *(f"candidate{i+1}" for i in range(args.repeats)), "pct", "class"))
        for row in rows:
            n, policy = baseline[row]
            counts = {"pin": [], "new": []}
            for rep in range(args.repeats):
                order = (("pin", launch["pin"]), ("new", launch["new"]))
                if rep % 2:
                    order = order[::-1]
                for label, tree in order:
                    work = out / f"{row}-{label}-{rep + 1}"
                    work.mkdir()
                    row_env = env.copy()
                    # Every engine must load its own pinned sidecars.  Equal-length
                    # launch aliases keep this environment field matched too.
                    row_env["NELISP_HOME"] = str(tree)
                    if row == "ldsw":
                        ldsw = fixtures / f"ldsw-{label}"
                        ldsw.mkdir(exist_ok=True)
                        row_env["SELFGATE_LDSWDIR"] = str(ldsw)
                        if not (ldsw / "ncp-only.elc").exists():
                            form = f'(progn (nemacs-runtime-dump-reinit) (load "{root}/tools/ai/selfgate/ir-ldsw-row.el" nil t t) (selfgate-ldsw-prepare))'
                            with (work / "prepare.log").open("w") as log:
                                subprocess.run(["bash", "-c", 'ulimit -v 8388608; exec taskset -c "$1" timeout 900 "$2" --cold-load-from "$3" --eval "$4"', "prepare", str(args.cpu), str(tree / "target/nelisp"), str(tree / "build/nemacs-runtime.dump"), form], cwd=root, env=row_env, stdout=log, stderr=subprocess.STDOUT, check=True)
                    values = []
                    for count in ([n] if policy == "window" else [0, n]):
                        log_path = work / f"run-{count}.log"
                        with log_path.open("w") as log:
                            process = subprocess.run(["bash", str(driver), str(tree), row, str(count), policy, str(work), str(args.cpu), str(window), env.get("TMPDIR", str(root / ".lane-tmp/tmp"))], cwd=root, env=row_env, stdout=log, stderr=subprocess.STDOUT)
                        raw = log_path.read_text(errors="replace")
                        numbers = re.findall(r"^([0-9]+)$", raw, re.M)
                        if process.returncode or len(numbers) != 1:
                            print(f"ERROR {row} {label} {rep + 1}: {log_path}", flush=True)
                            values = []
                            break
                        values.append(int(numbers[0]))
                    value = ((values[0] if policy == "window" else values[1] - values[0]) // n) if values else None
                    counts[label].append(value)
                    print(row, label, rep + 1, value, flush=True)
            if all(v is not None for series in counts.values() for v in series):
                pct = (sum(counts["new"]) / sum(counts["pin"]) - 1) * 100
                status = "within-limit" if pct <= 0.3 else "regression"
                writer.writerow((row, *counts["pin"], *counts["new"], f"{pct:+.4f}", status))
            else:
                errors = True
                writer.writerow((row, *counts["pin"], *counts["new"], "NA", "ERROR"))
    for label, tree in (("pin", pin), ("new", root)):
        for name, expected in metadata["artifacts"][label].items():
            actual = hashlib.sha256((tree / name).read_bytes()).hexdigest()
            if actual != expected:
                raise SystemExit(f"Artifact changed during measurement: {tree / name}")
    if errors:
        raise SystemExit(1)


if __name__ == "__main__":
    main()
