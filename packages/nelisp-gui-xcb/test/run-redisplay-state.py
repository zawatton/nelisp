#!/usr/bin/env python3
"""Check cursor, menu bar and mode-line box after state changes by timers.

run-redisplay-state.py EDITOR    compare with redisplay-state.expected

The expected lines state GNU Emacs 31.1 behaviour, read through nelisp
painter internals, so GNU cannot record them.  Needs xvfb-run.
"""
import runpy
import subprocess
import sys
import tempfile
from pathlib import Path

HERE = Path(__file__).resolve().parent
LINE_MOTION = runpy.run_path(str(HERE / "run-line-motion.py"))


def main():
    editor = sys.argv[1]
    golden = HERE / "redisplay-state.expected"
    with tempfile.TemporaryDirectory() as home:
        out = Path(home) / "out"
        out.touch()
        env = LINE_MOTION["environment"](home, out)
        command = [str(Path(editor).resolve()), "-Q", "-l",
                   str(HERE / "redisplay-state.el")]
        subprocess.run(["xvfb-run", "-a", "-n", "5100", "-s", "-screen 0 1280x900x24"]
                       + command, cwd=home, env=env, timeout=120,
                       stdout=subprocess.DEVNULL,
                       stderr=subprocess.DEVNULL, check=False)
        lines = out.read_text(encoding="utf-8").splitlines()
    if lines[-1:] != ["DONE"] or any(x.startswith("ERROR") for x in lines):
        sys.exit(f"redisplay-state: the probe failed: {[x for x in lines if x.startswith('ERROR')][:4] or lines[-2:]}")
    expected = golden.read_text(encoding="utf-8").splitlines()
    wrong = [(a, b) for a, b in zip(expected, lines) if a != b]
    for a, b in wrong[:8]:
        print(f"GNU  {a}\nhere {b}")
    equal = len(expected) - len(wrong)
    print(f"redisplay-state: {equal} of {len(expected)} lines equal, {len(lines)} written")
    sys.exit(bool(wrong) or len(lines) != len(expected))


if __name__ == "__main__":
    main()
