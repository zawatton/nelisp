#!/usr/bin/env python3
"""Generate fixtures, run fresh editors in pairs, and retain timings and checks."""

import argparse
import hashlib
import json
import math
import os
from pathlib import Path
import re
import statistics
import subprocess
import sys

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
MIB = 1024 * 1024
MARKER = b"eo2-tail-marker-57"
LINE = "line: the quick brown fox 日本語の文章 jumps over the lazy dog\n".encode()
SAVED_EDIT = "saved edit 日本語\n".encode()
UNSAVED_EDIT = "unsaved edit 日本語\n".encode()
CASES = ("large", "long", "autosave", "backup-rename", "backup-copy",
         "filter", "rpc", "ime", "vc", "recover")
DIAGNOSTICS = ("rpc-ascii", "recover-same-window", "quail-unread")


def exact_lines(size, line=LINE):
    count, remaining = divmod(size, len(line))
    return line * count + b"x" * remaining


def fixtures(case, directory):
    directory.mkdir()
    if case == "large":
        suffix = exact_lines(128 * 1024, b"ordinary trailing text\n")
        prefix = exact_lines(20 * MIB - len(MARKER) - len(suffix))
        (directory / "large.txt").write_bytes(prefix + MARKER + suffix)
    elif case == "long":
        (directory / "long.txt").write_bytes(b"x" * (2 * MIB) + b"\n")
    elif case == "autosave":
        for index in range(20):
            (directory / f"auto-{index:02d}.txt").write_bytes(
                exact_lines(64 * 1024 - 5) + f"{index:04d}\n".encode())
    elif case.startswith("backup-"):
        file = directory / "backup.txt"
        file.write_bytes(exact_lines(1280 * 1024))
        return file.stat().st_ino
    elif case.startswith("recover"):
        file = directory / "recover.txt"
        auto = directory / "#recover.txt#"
        file.write_bytes(exact_lines(1280 * 1024))
        auto.write_bytes(file.read_bytes() + UNSAVED_EDIT)
        os.utime(file, (1_750_000_000, 1_750_000_000))
        os.utime(auto, (1_750_000_010, 1_750_000_010))
    elif case == "vc":
        repo = directory / "git"
        repo.mkdir()
        env = dict(os.environ, GIT_CONFIG_NOSYSTEM="1", GIT_CONFIG_GLOBAL="/dev/null")

        def git(*args):
            subprocess.run(["git", *args], cwd=repo, env=env, check=True,
                           stdout=subprocess.DEVNULL)

        git("init", "-q")
        for index in range(2000):
            (repo / f"f{index:04d}.txt").write_text(f"original {index}\n")
        git("add", "--", ".")
        git("-c", "user.name=Census", "-c", "user.email=census@example.invalid",
            "commit", "-qm", "Synthetic baseline")
        for index in range(20):
            with (repo / f"f{index:04d}.txt").open("a") as file:
                file.write("unstaged change\n")
    return None


def require(check, message):
    if not check:
        raise ValueError(message)


def verify(case, directory, inode, result):
    if case == "autosave":
        for file in sorted(directory.glob("auto-*.txt")):
            index = int(file.stem.split("-")[-1])
            expected = exact_lines(64 * 1024 - 5) + f"{index:04d}\n".encode()
            require(file.read_bytes() == expected, f"{file.name} changed on disk")
            auto = directory / f"#{file.name}#"
            require(auto.read_bytes() == expected + UNSAVED_EDIT, f"{auto.name} bytes")
    elif case.startswith("backup-"):
        file, backup = directory / "backup.txt", directory / "backup.txt~"
        expected = exact_lines(1280 * 1024)
        require(backup.read_bytes() == expected, "Backup contents")
        require(file.read_bytes() == expected + SAVED_EDIT, "Saved contents")
        if case == "backup-rename":
            require(backup.stat().st_ino == inode != file.stat().st_ino, "Backup rename")
        else:
            require(backup.stat().st_ino != inode == file.stat().st_ino, "Backup copy")
    elif case == "filter" or case.startswith("recover"):
        if case == "filter":
            data = ((b"0123456789" * 410)[:4095] + b"\n") * (50 * MIB // 4096)
            size = len(data)
        else:
            original = exact_lines(1280 * 1024)
            data = original + UNSAVED_EDIT
            size = len(data.decode())
            require((directory / "recover.txt").read_bytes() == original,
                    "Recovery changed original on disk")
        digest = hashlib.sha256(data).hexdigest()
        suffix = ")" if case == "filter" else " t)"
        require(result == f'({size} "{digest}"{suffix}', f"Expected size and SHA-256 for {case}")


def percentile(samples, quantile):
    return sorted(samples)[math.ceil(len(samples) * quantile) - 1]


def parse(stdout):
    report = {"metrics": {}, "probes": {}}
    for line in stdout.splitlines():
        if line.startswith("EO2 RESULT "):
            report["result"] = line.removeprefix("EO2 RESULT ")
        elif line.startswith("EO2 METRIC "):
            _, _, key, value = line.split()
            report["metrics"][key] = float(value)
        elif line.startswith("EO2 PROBE "):
            _, _, function, calls, total, tier, path = line.split(maxsplit=6)
            report["probes"][function] = {
                "calls": int(calls), "ms": float(total), "tier": tier, "path": path,
            }
        elif line.startswith("EO2 SAMPLES "):
            samples = list(map(float, line.split()[2:]))
            require(len(samples) == 500, "Expected exactly 500 key timings")
            report["samples_ms"] = samples
            report["metrics"]["median-key"] = statistics.median(samples)
            report["metrics"]["p99-key"] = percentile(samples, 0.99)
    return report


def run(args, case, engine, index):
    directory = args.out / f"{case}-{index:02d}-{engine}"
    directory.mkdir()
    for subdir in ("cwd", "home/.cache", "home/.config", "home/.local/share", "tmp"):
        (directory / subdir).mkdir(parents=True)
    data = directory / "fixtures"
    inode = fixtures(case, data)
    env = dict(os.environ, HOME=str(directory / "home"), TMPDIR=str(directory / "tmp"),
               LC_ALL="C.UTF-8", TZ="UTC", NELISP_HOME=str(ROOT),
               NELISP_GNU_LISP=str(ROOT / "vendor/emacs-lisp"),
               GIT_CONFIG_NOSYSTEM="1", GIT_CONFIG_GLOBAL="/dev/null",
               XDG_CACHE_HOME=str(directory / "home/.cache"),
               XDG_CONFIG_HOME=str(directory / "home/.config"),
               XDG_DATA_HOME=str(directory / "home/.local/share"),
               EO2_FIXTURES=str(data), EO2_CHILD=str(HERE / "child.py"),
               EO2_PYTHON=sys.executable)
    env.pop("EO2_PROFILE", None)
    if args.skk_path:
        env["EO2_SKK_PATH"] = str(args.skk_path.resolve())
    if args.profile:
        env["EO2_PROFILE"] = "1"
    expression = f'(load {json.dumps(str(HERE / "workloads.el"))} nil t t)'
    expression += f' (eo2-main "{case}") (kill-emacs 0)'
    if engine == "nl":
        expression = "(nemacs-runtime-dump-reinit) " + expression
        command = [str(args.nl), "--cold-load-from", str(args.dump)]
    else:
        command = [str(args.gnu), "-Q", "--batch"]
    command += ["--eval", f"(progn {expression})"]
    if args.trace_vc and case == "vc":
        command = ["strace", "-f", "-e", "trace=execve,execveat", "-o",
                   str(directory / "exec.log"), *command]
    if args.trace_rpc and case.startswith("rpc"):
        command = ["strace", "-ff", "-tt", "-s", "256", "-e", "trace=read,write,poll,ppoll",
                   "-o", str(directory / "pipe.log"), *command]
    with (directory / "stdout").open("wb") as stdout, (directory / "stderr").open("wb") as stderr:
        process = subprocess.run(["taskset", "-c", args.cpu, *command], env=env,
                                 cwd=directory / "cwd", stdin=subprocess.DEVNULL,
                                 stdout=stdout, stderr=stderr, timeout=args.timeout)
    report = parse((directory / "stdout").read_text(encoding="utf-8"))
    try:
        require(process.returncode == 0, f"{engine} exit {process.returncode}")
        require("result" in report, "Missing completion marker")
        verify(case, data, inode, report["result"])
    except (OSError, ValueError) as problem:
        report["error"] = str(problem)
    if args.trace_vc and case == "vc":
        trace = (directory / "exec.log").read_text()
        report["metrics"]["git-spawns"] = len(re.findall(
            r'execve\("[^"]*/git".*?= 0(?:\n|$)', trace))
    if case == "filter" and "stream" in report["metrics"]:
        report["metrics"]["MB/s"] = 50 * MIB / 1000 / report["metrics"]["stream"]
    return report


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--nl", type=Path, default=ROOT / "target/nelisp")
    parser.add_argument("--dump", type=Path, default=ROOT / "build/nemacs-runtime.dump")
    parser.add_argument("--gnu", type=Path, required=True)
    parser.add_argument("--out", type=Path, required=True)
    parser.add_argument("--cpu", default="3")
    parser.add_argument("--runs", type=int, default=3)
    parser.add_argument("--timeout", type=int, default=90)
    parser.add_argument("--engine", choices=("both", "nl", "gnu"), default="both")
    parser.add_argument("--profile", action="store_true")
    parser.add_argument("--trace-vc", action="store_true")
    parser.add_argument("--trace-rpc", action="store_true")
    parser.add_argument("--skk-path", type=Path, help="DDSKK Lisp directory")
    parser.add_argument("cases", nargs="*", metavar="CASE")
    args = parser.parse_args()
    available = (*CASES, "skk") if args.skk_path else CASES
    recognized = (*available, *DIAGNOSTICS)
    if args.runs < 1 or set(args.cases) - set(recognized):
        parser.error(f"Use at least one run and cases from {', '.join(recognized)}")
    for name in ("nl", "gnu", "dump", "out"):
        setattr(args, name, getattr(args, name).resolve())
    args.out.mkdir(parents=True, exist_ok=False)
    if args.engine == "both" and args.nl.samefile(args.gnu):
        parser.error("The NeLisp and GNU executables must be distinct")
    engines = ("nl", "gnu") if args.engine == "both" else (args.engine,)
    reports = {}
    success = True
    for case in args.cases or available:
        rows = []
        for index in range(1, args.runs + 1):
            for engine in engines:
                try:
                    report = run(args, case, engine, index)
                except (OSError, ValueError, subprocess.SubprocessError) as problem:
                    report = {"error": str(problem)}
                rows.append(dict(report, engine=engine, run=index))
                print(case, index, engine, report.get("error", report.get("metrics")), flush=True)
        results = {row.get("result") for row in rows}
        matched = len(results) == 1 and all("error" not in row for row in rows)
        success &= matched
        reports[case] = {"matched": matched, "runs": rows}
        print(case, "matched" if matched else f"failed parity: {results}", flush=True)
        (args.out / "summary.json").write_text(json.dumps(reports, indent=2, ensure_ascii=False) + "\n")
    return 0 if success else 1


if __name__ == "__main__":
    sys.exit(main())
