#!/usr/bin/env python3
"""Compare line motion above a folded Org outline with GNU Emacs 31.1.

run-fold-margin.py EDITOR            compare with fold-margin.gnu
run-fold-margin.py EDITOR --record   store the results of GNU Emacs

Needs xvfb-run.
"""
import runpy
import subprocess
import sys
import tempfile
from pathlib import Path

HERE = Path(__file__).resolve().parent
LINE_MOTION = runpy.run_path(str(HERE / "run-line-motion.py"))
CASES = ["nil 300", "nil 1000", "t 300", "t 1000"]


def main():
    editor = sys.argv[1]
    golden = HERE / "fold-margin.gnu"
    lines = []
    for case in CASES:
        with tempfile.TemporaryDirectory() as home:
            out = Path(home) / "out"
            out.touch()
            env = LINE_MOTION["environment"](home, out)
            env["FOLD_MARGIN"] = case
            command = [str(Path(editor).resolve()), "-Q", "-l",
                       str(HERE / "fold-margin.el")]
            subprocess.run(["xvfb-run", "-a", "-s", "-screen 0 1280x900x24"]
                           + command, cwd=home, env=env, timeout=240,
                           stdout=subprocess.DEVNULL,
                           stderr=subprocess.DEVNULL, check=False)
            got = out.read_text(encoding="utf-8").splitlines()
        if got[-1:] != ["DONE"]:
            sys.exit(f"fold-margin: the probe failed for {case}: {got[-2:]}")
        lines += got[:-1]
    lines.append("DONE")
    if lines[-1:] != ["DONE"] or any(x.startswith("ERROR") for x in lines):
        sys.exit(f"fold-margin: the probe failed: {[x for x in lines if x.startswith('ERROR')][:4] or lines[-2:]}")
    if sys.argv[2:] == ["--record"]:
        golden.write_text("\n".join(lines) + "\n", encoding="utf-8")
        return
    expected = golden.read_text(encoding="utf-8").splitlines()
    wrong = [(a, b) for a, b in zip(expected, lines) if a != b]
    for a, b in wrong[:8]:
        print(f"GNU  {a}\nhere {b}")
    equal = len(expected) - len(wrong)
    print(f"fold-margin: {equal} of {len(expected)} lines equal, {len(lines)} written")
    sys.exit(bool(wrong) or len(lines) != len(expected))


if __name__ == "__main__":
    main()
