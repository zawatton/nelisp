#!/usr/bin/env python3
"""Run each stage 5 case in a fresh GNU or NeLisp process with private caches.

NeLisp interactive cases use util-linux script for a controlling PTY.
GNU runs the corresponding cases in its foreground daemon, with
noninteractive nil. The Elisp checks startup mode and writes the verdict
to a file.
"""

import argparse
import json
import os
from pathlib import Path
import shlex
import subprocess
import tempfile


TEST = Path(__file__).with_suffix(".el").resolve()
CASES = ("batch", "interactive", "redefined", "deny", "fallback", "advice")


def run_case(gnu, tree, case, binary, dump):
    with tempfile.TemporaryDirectory(prefix="nc-stage5-") as name:
        root = Path(name)
        for directory in ("home", "tmp", "user", "cache", "runtime", "config", "data"):
            (root / directory).mkdir(mode=0o700)
        env = dict(os.environ, HOME=str(root / "home"), TMPDIR=str(root / "tmp"),
                   XDG_CACHE_HOME=str(root / "cache"), XDG_RUNTIME_DIR=str(root / "runtime"),
                   XDG_CONFIG_HOME=str(root / "config"), XDG_DATA_HOME=str(root / "data"),
                   TERM="xterm", LC_ALL="C.UTF-8", NC_STAGE5_ROOT=name, NC_STAGE5_CASE=case,
                   NEMACS_USER_EMACS_DIRECTORY=str(root / "user"))
        source = root / "leaf.el"
        source.write_text(";;; -*- lexical-binding: t; -*-\n(defun nc-stage5-leaf () 17)\n")
        subprocess.run(
            [gnu, "-Q", "--batch", "--eval",
             f"(setq user-emacs-directory {json.dumps(str(root / 'user'))} "
             f"native-comp-eln-load-path '({json.dumps(str(root / 'eln'))}))",
             "-f", "batch-byte-compile", str(source)],
            env=env, cwd=root, check=True, timeout=30, capture_output=True,
        )
        if tree:
            env["NEMACS_NELISP"] = str(tree / binary)
            command = [str(tree / "bin/nemacs"), "-Q", "--no-banner", "--runtime-dump",
                       str(tree / dump),
                       "--batch" if case == "batch" else "-nw"]
        else:
            command = [gnu, "-Q", "--batch" if case == "batch" else "--fg-daemon=nc-stage5"]
        command.extend(["-l", str(TEST)])
        if tree and case != "batch":
            command = ["script", "-qefc", shlex.join(command), "/dev/null"]
        result = subprocess.run(command, env=env, cwd=root, timeout=180,
                                stdin=subprocess.DEVNULL, stdout=subprocess.PIPE,
                                stderr=subprocess.STDOUT)
        verdict = root / "result"
        if result.returncode == 0 and verdict.is_file() and verdict.read_text() == "PASS\n":
            return None
        detail = verdict.read_text().strip() if verdict.is_file() else "missing verdict"
        output = result.stdout
        if len(output) > 1600:
            output = output[:800] + b"\n...\n" + output[-800:]
        return f"{detail} (exit {result.returncode})\n{output.decode(errors='replace')}"


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--gnu", default="emacs-31.1")
    parser.add_argument("--tree", action="append", type=lambda value: Path(value).resolve())
    parser.add_argument("--binary", type=Path, default=Path("target/nelisp"),
                        help="NeLisp executable, relative to each --tree or absolute")
    parser.add_argument("--dump", type=Path, default=Path("build/nemacs-runtime.dump"),
                        help="NeLisp heap dump, relative to each --tree or absolute")
    parser.add_argument("--case", action="append", choices=CASES)
    parser.add_argument("--skip-gnu", action="store_true")
    args = parser.parse_args()
    failed = False
    trees = ([] if args.skip_gnu else [None]) + (args.tree or [])
    if not trees:
        parser.error("--skip-gnu requires at least one --tree")
    for tree in trees:
        for case in args.case or CASES:
            try:
                failure = run_case(args.gnu, tree, case, args.binary, args.dump)
            except (subprocess.SubprocessError, OSError) as err:
                failure = str(err)
            print(f"{tree or 'GNU 31.1'} {case}: {failure or 'PASS'}", flush=True)
            failed |= failure is not None
    return int(failed)


if __name__ == "__main__":
    raise SystemExit(main())
