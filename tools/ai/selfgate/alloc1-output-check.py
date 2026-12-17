#!/usr/bin/env python3
"""Compare the alloc1 typing/font-lock row outputs with GNU Emacs 31.1."""
from __future__ import annotations

import argparse
import hashlib
import json
import os
import re
import resource
import shutil
import subprocess
import tempfile
from pathlib import Path


ROOT = Path(__file__).resolve().parents[3]
ROWS = {"alty": "ir-alty-row.el", "alfl": "ir-alfl-row.el"}


def run_lisp(binary: str, row: str, cpus: str, cwd: Path, home: Path, tmp: Path,
             target: bool, dump: Path | None) -> tuple[str, str]:
    row_file = ROOT / "tools/ai/selfgate" / ROWS[row]
    eval_form = f"(progn (defun pcf-ir-request (&rest _args) nil)"
    if target:
        assert dump is not None
        eval_form = ("(progn (nemacs-runtime-dump-reinit) "
                     f"(load {json.dumps(str(row_file))} nil t t) "
                     "(defun pcf-ir-request (&rest _args) nil) ")
    eval_form += f"(selfgate-{row} 1))"
    command = ["taskset", "-c", cpus, str(Path(binary).resolve())]
    if target:
        command += ["--cold-load-from", str(dump)]
    else:
        command += ["-Q", "--batch", "-l", str(row_file)]
    command += ["--eval", eval_form]
    env = dict(os.environ, HOME=str(home), TMPDIR=str(tmp), LC_ALL="C")

    def limit_memory() -> None:
        cap = 8 * 1024**3
        resource.setrlimit(resource.RLIMIT_AS, (cap, cap))

    result = subprocess.run(command, cwd=cwd, env=env, text=True,
                            stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                            stdin=subprocess.DEVNULL, timeout=1800,
                            preexec_fn=limit_memory, check=False)
    if result.returncode:
        raise RuntimeError(f"{row} {'NeLisp' if target else 'GNU'} exited "
                           f"{result.returncode}:\n{result.stdout[-4000:]}\n{result.stderr[-4000:]}")
    marker = f"{row.upper()}-RESULT "
    matches = re.findall(rf"^{re.escape(marker)}.*$", result.stdout, re.MULTILINE)
    if len(matches) != 1:
        raise RuntimeError(f"{row}: expected one result line, found {len(matches)}; "
                           f"stdout={result.stdout[-4000:]!r}")
    return matches[0], result.stdout


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--gnu", required=True, help="GNU Emacs 31.1 executable")
    parser.add_argument("--binary", required=True, help="candidate target/nelisp")
    parser.add_argument("--dump", required=True, help="candidate build/nemacs-runtime.dump")
    parser.add_argument("--cpus", required=True, help="already-idle allowed CPU list")
    parser.add_argument("--out", required=True, type=Path, help="JSON evidence path")
    parser.add_argument("rows", nargs="+", choices=sorted(ROWS))
    args = parser.parse_args()
    args.gnu = shutil.which(args.gnu) or str(Path(args.gnu).resolve())
    args.binary = str(Path(args.binary).resolve())
    args.dump = str(Path(args.dump).resolve())
    evidence = {"gnu": args.gnu, "binary_sha256": hashlib.sha256(Path(args.binary).read_bytes()).hexdigest(),
                "dump_sha256": hashlib.sha256(Path(args.dump).read_bytes()).hexdigest(),
                "rows": {}}
    with tempfile.TemporaryDirectory(prefix="alloc1-output-") as td:
        root = Path(td)
        for row in args.rows:
            runs = {}
            for label, binary, target in (("gnu", args.gnu, False),
                                           ("nelisp", args.binary, True)):
                isolated = root / row / label
                cwd, home, tmp = (isolated / "cwd", isolated / "home", isolated / "tmp")
                for directory in (cwd, home, tmp):
                    directory.mkdir(parents=True, exist_ok=True)
                line, _ = run_lisp(binary, row, args.cpus, cwd, home, tmp,
                                   target, Path(args.dump) if target else None)
                runs[label] = line
            if runs["gnu"] != runs["nelisp"]:
                raise SystemExit(f"{row}: GNU/NeLisp output mismatch: {runs}")
            evidence["rows"][row] = {**runs, "matches_gnu": True}
    args.out.parent.mkdir(parents=True, exist_ok=True)
    args.out.write_text(json.dumps(evidence, indent=2) + "\n")
    print(json.dumps(evidence, indent=2))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
