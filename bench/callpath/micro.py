#!/usr/bin/env python3
"""Compare net ns per call using two trip counts in fresh processes."""

import argparse
import os
from pathlib import Path
import resource
import shutil
from statistics import median
import subprocess
import tempfile


HERE = Path(__file__).resolve().parent
REPO = HERE.parents[1]
LIMIT = 8388608 * 1024


def rows(output):
    result = {}
    for line in output.splitlines():
        if line.startswith("CALLPATH\t"):
            _, name, _, active, control = line.split("\t")
            result[name] = (float(active), float(control))
    if "CALLPATH-DONE" not in output.splitlines() or len(result) != 5:
        raise RuntimeError(output)
    return result


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--runtime", nargs=3, metavar=("LABEL", "BINARY", "DUMP"),
                        action="append", default=[])
    parser.add_argument("--cpu", type=int, default=18)
    parser.add_argument("--reps", type=int, default=5)
    parser.add_argument("--low", type=int, default=200_000)
    parser.add_argument("--high", type=int, default=1_200_000)
    parser.add_argument("--scratch", type=Path, default=REPO / ".lane-tmp")
    args = parser.parse_args()
    if args.low < 1 or args.high <= args.low or args.reps < 1:
        parser.error("Expected positive counts with low < high")
    os.sched_setaffinity(0, {args.cpu})
    resource.setrlimit(resource.RLIMIT_AS, (LIMIT, LIMIT))
    args.scratch.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(prefix="callpath-", dir=args.scratch) as name:
        scratch = Path(name)
        env = os.environ.copy()
        env.update(TMPDIR=str(scratch), TMP=str(scratch), TEMP=str(scratch),
                   XDG_CACHE_HOME=str(scratch / "cache"))
        for fixture in ("identity.el", "cases.el"):
            shutil.copyfile(HERE / fixture, scratch / fixture)
        gnu = ["emacs-31.1", "-Q", "--batch"]
        subprocess.run([*gnu, "-f", "batch-byte-compile", "identity.el", "cases.el"],
                       cwd=scratch, env=env, check=True, timeout=120)
        engines = [("gnu-bytecode", gnu, "-l", False)]
        for label, binary, dump in args.runtime:
            command = [str(Path(binary).resolve()), "--cold-load-from", str(Path(dump).resolve()),
                       "--eval", "(nemacs-runtime-dump-reinit)"]
            engines.extend((f"{label}-{tier}", command, "--load", tier == "fx")
                           for tier in ("bytecode", "fx"))
        results = {}
        print("engine\trow\trep\tnet_ns\tactive_ns\tcontrol_ns", flush=True)
        for rep in range(args.reps):
            for label, command, load, fx in engines[::1 if rep % 2 == 0 else -1]:
                run_env = dict(env, CALLPATH_IDENTITY=str(scratch / "identity.elc"),
                               CALLPATH_CASES=str(scratch / ("cases.el" if fx else "cases.elc")))
                if fx:
                    run_env["CALLPATH_FX"] = "1"
                if rep % 2:
                    run_env["CALLPATH_CONTROL_FIRST"] = "1"
                data = {}
                counts = (args.low, args.high) if rep % 2 == 0 else (args.high, args.low)
                for count in counts:
                    run_env["CALLPATH_N"] = str(count)
                    output = subprocess.run([*command, load, str(HERE / "micro.el")],
                                            cwd=scratch, env=run_env, check=True, text=True,
                                            stdout=subprocess.PIPE, timeout=180).stdout
                    data[count] = rows(output)
                scale = 1e9 / (args.high - args.low)
                for row, (active, control) in data[args.high].items():
                    low_active, low_control = data[args.low][row]
                    a, b = (active - low_active) * scale, (control - low_control) * scale
                    results.setdefault((label, row), []).append(a - b)
                    print(f"{label}\t{row}\t{rep + 1}\t{a-b:.2f}\t{a:.2f}\t{b:.2f}", flush=True)
        for (label, row), samples in results.items():
            print(f"median\t{label}\t{row}\t{median(samples):.2f}\t"
                  f"{min(samples):.2f}..{max(samples):.2f}")


if __name__ == "__main__":
    main()
