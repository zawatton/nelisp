#!/usr/bin/env python3
"""Measure the orginv1 workloads with its exact fixtures and bytecode overlay."""

import argparse
import hashlib
import os
from pathlib import Path
import resource
import runpy
import shutil
import subprocess
import time


def copy_inputs(investigation, output):
    shutil.copyfile(investigation / "workload.el", output / "workload.el")
    environment = (investigation / "environment.el").read_text()
    (output / "environment.el").write_text(
        environment.replace('(getenv "HOME")', '(getenv "CALLPATH_ISOLATION")'))
    for name in ("elc", "fixtures"):
        shutil.copytree(investigation / name, output / name)
    manifest = (investigation / "elc-manifest.tsv").read_text().splitlines()
    for row in manifest:
        filename, expected, _ = row.split("\t")
        if hashlib.sha256((output / "elc" / filename).read_bytes()).hexdigest() != expected:
            raise RuntimeError(f"Overlay hash mismatch for {filename}")


def wait_for(path, process, deadline):
    while not path.exists():
        if process.poll() is not None:
            raise RuntimeError(f"Exit {process.returncode} before {path}")
        if time.monotonic() >= deadline:
            raise TimeoutError(path)
        time.sleep(0.04)


def run(output, command, workload, mode):
    inputs = output.parent
    output.mkdir()
    temp = output / "temp"
    temp.mkdir()
    env = {key: val for key, val in os.environ.items()
           if not key.startswith(("NELISP_", "NEMACS_", "EMACS"))}
    env.update(OI_ROOT=str(inputs), OI_OUT=str(output),
               OI_FIXTURES=str(inputs / "fixtures"), OI_LOAD_ELC=str(inputs / "elc"),
               OI_TMP=str(temp), OI_WORK=workload, OI_MODE=mode, OI_DATE="2026-12-12",
               CALLPATH_ISOLATION=str(output), XDG_CACHE_HOME=str(output / "cache"),
               XDG_CONFIG_HOME=str(output / "config"), XDG_DATA_HOME=str(output / "share"),
               TMPDIR=str(temp), TMP=str(temp), TEMP=str(temp), LC_ALL="C.UTF-8",
               TZ="Asia/Tokyo")
    if command[0] == "emacs-31.1":
        command = [command[0], f"--init-directory={output / '.emacs.d'}", *command[1:]]
    if mode == "callgrind":
        command = ["valgrind", "--tool=callgrind", "--instr-atstart=no",
                   "--vgdb-prefix=./vgdb", "--dump-line=no",
                   "--callgrind-out-file=callgrind.out", "--log-file=valgrind.log", *command]
    deadline = time.monotonic() + 1200
    with (output / "stdout").open("w") as stdout, (output / "stderr").open("w") as stderr:
        process = subprocess.Popen(command, cwd=output, env=env, stdin=subprocess.DEVNULL,
                                   stdout=stdout, stderr=stderr)
        try:
            if mode == "callgrind":
                def control(option):
                    subprocess.run(["callgrind_control", "--vgdb-prefix=./vgdb",
                                    *option, str(process.pid)],
                                   cwd=output, env=env, stdout=subprocess.DEVNULL,
                                   check=True, timeout=20)
                wait_for(output / "ready", process, deadline)
                control(["-i", "on"])
                control(["-z"])
                (output / "start").touch()
                wait_for(output / "finished", process, deadline)
                control(["--dump=workload"])
                control(["-i", "off"])
                (output / "continue").touch()
            status = process.wait(timeout=max(1, deadline - time.monotonic()))
        finally:
            if process.poll() is None:
                process.kill()
                process.wait()
    lines = (output / "stdout").read_text().splitlines()
    if status != 0 or "OI-DONE" not in lines:
        raise RuntimeError(f"Org workload failed in {output}")
    return next(line for line in lines if line.startswith("TIME\t"))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("investigation", type=Path, help="orginv1 .lane-tmp directory")
    parser.add_argument("mode", choices=("timing", "callgrind"))
    parser.add_argument("--out", type=Path, required=True)
    parser.add_argument("--runtime", nargs=3, metavar=("LABEL", "BINARY", "DUMP"),
                        action="append", default=[])
    parser.add_argument("--cpu", type=int, default=18)
    parser.add_argument("--reps", type=int, default=1)
    args = parser.parse_args()
    os.sched_setaffinity(0, {args.cpu})
    limit = 8388608 * 1024
    resource.setrlimit(resource.RLIMIT_AS, (limit, limit))
    output = args.out.resolve()
    output.mkdir(parents=True)
    copy_inputs(args.investigation, output)
    workload = str(output / "workload.el")
    commands = [
        ("gnu", ["emacs-31.1", "-Q", "--batch", "-l", workload], None),
    ]
    for label, binary, dump in args.runtime:
        image = Path(binary).resolve()
        commands.append((label, [str(image), "--cold-load-from", str(Path(dump).resolve()),
                                 "--eval", "(nemacs-runtime-dump-reinit)",
                                 "--load", workload], image))
    functions = ("nl_n4_push_words", "m5_fx_call_subr_resolved", "wf_bytecode_call",
                 "wf_bytecode_call_leaf", "nc_call", "funcall_subr")
    profile = runpy.run_path(str(args.investigation / "read-callgrind.py"))
    quiet_check = runpy.run_path(str(args.investigation / "run.py"))["wait_for_quiet_cpu"]
    for work in ("parse", "agenda"):
        expected_result = None
        for rep in range(args.reps):
            for label, command, image in commands[::1 if rep % 2 == 0 else -1]:
                run_dir = output / f"{work}-{label}-{rep + 1}"
                occupancy = quiet_check(args.cpu) if args.mode == "timing" else None
                timing = run(run_dir, command, work, args.mode)
                result = (run_dir / "result.txt").read_bytes()
                if expected_result is None:
                    expected_result = result
                elif result != expected_result:
                    raise RuntimeError(f"Different Org output in {run_dir}")
                print(f"{label}\t{rep + 1}\t{timing}\t{occupancy}", flush=True)
                if args.mode == "callgrind":
                    raw = run_dir / "callgrind.out.1"
                    symbols = profile["nm"](image) if image else {}
                    total, self_ir, calls, _, _ = profile["parse"](raw, symbols)
                    print(f"{label}\t{work}\tIr\t{total}", flush=True)
                    for name in functions:
                        if calls[name]:
                            print(f"{label}\t{work}\t{name}\t{calls[name]}\t"
                                  f"{self_ir[name] / calls[name]:.2f}", flush=True)
                    for path in run_dir.glob("callgrind.out*"):
                        path.unlink()


if __name__ == "__main__":
    main()
