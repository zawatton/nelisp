#!/usr/bin/env python3
"""Compare horizontal scrolling with GNU Emacs 31.1, in a GUI or a terminal.

run-auto-hscroll.py gui|tty EDITOR            compare with the stored results
run-auto-hscroll.py gui|tty EDITOR --record   store the results of GNU Emacs

The GUI needs xvfb-run.  For Japanese text it is only checked there that point
is visible: the columns depend on the advance of the fallback font.
"""
import runpy
import subprocess
import sys
import tempfile
from pathlib import Path

HERE = Path(__file__).resolve().parent
LINE_MOTION = runpy.run_path(str(HERE / "run-line-motion.py"))


def main():
    mode, editor = sys.argv[1:3]
    golden = HERE / f"auto-hscroll.{mode}.gnu"
    with tempfile.TemporaryDirectory() as home:
        out = Path(home) / "out"
        out.touch()
        env = LINE_MOTION["environment"](home, out)
        command = [str(Path(editor).resolve()), "-Q", "-l",
                   str(HERE / "auto-hscroll.el")]
        if mode == "tty":
            LINE_MOTION["run_tty"](command[:1] + ["-nw"] + command[1:], home, env)
        else:
            subprocess.run(["xvfb-run", "-a", "-s", "-screen 0 1280x900x24"]
                           + command, cwd=home, env=env, timeout=120,
                           stdout=subprocess.DEVNULL,
                           stderr=subprocess.DEVNULL, check=False)
        lines = out.read_text(encoding="utf-8").splitlines()
    if lines[-1:] != ["DONE"] or any(x.startswith("ERROR") for x in lines):
        sys.exit(f"{mode}: the probe did not finish: {lines[-2:]}")
    if sys.argv[3:] == ["--record"]:
        golden.write_text("\n".join(lines) + "\n", encoding="utf-8")
        return
    expected = golden.read_text(encoding="utf-8").splitlines()
    wrong = [(a, b) for a, b in zip(expected, lines) if a != b]
    for a, b in wrong[:8]:
        print(f"GNU  {a}\nhere {b}")
    equal = len(expected) - len(wrong)
    print(f"{mode}: {equal} of {len(expected)} lines equal, {len(lines)} written")
    sys.exit(bool(wrong) or len(lines) != len(expected))


if __name__ == "__main__":
    main()
