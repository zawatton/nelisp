#!/usr/bin/env python3
"""Compare window widths, pixel edges and scroll bars with GNU Emacs 31.1.

run-window-geometry.py EDITOR            compare with window-geometry.gnu
run-window-geometry.py EDITOR --record   store the results of GNU Emacs

Needs xvfb-run.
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
    golden = HERE / "window-geometry.gnu"
    with tempfile.TemporaryDirectory() as home:
        out = Path(home) / "out"
        out.touch()
        env = LINE_MOTION["environment"](home, out)
        command = [str(Path(editor).resolve()), "-Q", "-l",
                   str(HERE / "window-geometry.el")]
        subprocess.run(["xvfb-run", "-a", "-n", "5100", "-s", "-screen 0 1280x900x24"]
                       + command, cwd=home, env=env, timeout=120,
                       stdout=subprocess.DEVNULL,
                       stderr=subprocess.DEVNULL, check=False)
        lines = out.read_text(encoding="utf-8").splitlines()
    if lines[-1:] != ["DONE"] or any(x.startswith("ERROR") for x in lines):
        sys.exit(f"window-geometry: the probe failed: {[x for x in lines if x.startswith('ERROR')][:4] or lines[-2:]}")
    if sys.argv[2:] == ["--record"]:
        golden.write_text("\n".join(lines) + "\n", encoding="utf-8")
        return
    expected = golden.read_text(encoding="utf-8").splitlines()
    wrong = [(a, b) for a, b in zip(expected, lines) if a != b]
    for a, b in wrong[:8]:
        print(f"GNU  {a}\nhere {b}")
    equal = len(expected) - len(wrong)
    print(f"window-geometry: {equal} of {len(expected)} lines equal, {len(lines)} written")
    sys.exit(bool(wrong) or len(lines) != len(expected))


if __name__ == "__main__":
    main()
