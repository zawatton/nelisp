#!/usr/bin/env python3
"""Compare partial with full layouts in a GUI whose rows differ in height.

run-tall-rows.py EDITOR

Fails when a layout differs or when no edit was laid out partially.
Needs xvfb-run.
"""
import re
import runpy
import subprocess
import sys
import tempfile
from pathlib import Path

HERE = Path(__file__).resolve().parent
LINE_MOTION = runpy.run_path(str(HERE / "run-line-motion.py"))


def main():
    editor = sys.argv[1]
    with tempfile.TemporaryDirectory() as home:
        out = Path(home) / "out"
        out.touch()
        env = LINE_MOTION["environment"](home, out)
        command = [str(Path(editor).resolve()), "-Q", "-l",
                   str(HERE / "tall-rows.el")]
        subprocess.run(["xvfb-run", "-a", "-s", "-screen 0 1280x900x24"]
                       + command, cwd=home, env=env, timeout=200,
                       stdout=subprocess.DEVNULL,
                       stderr=subprocess.DEVNULL, check=False)
        lines = out.read_text(encoding="utf-8").splitlines()
    if lines[-1:] != ["DONE"] or any(x.startswith("ERROR") for x in lines):
        sys.exit(f"tall-rows: the probe failed: {[x for x in lines if x.startswith('ERROR')][:4] or lines[-2:]}")
    print("\n".join(lines[:-1]))
    partial = [int(n) for n in re.findall(r"heights?: (\d+) of \d+ edits partial", "\n".join(lines))]
    differ = re.search(r"; (\d+) of \d+ layouts differ", "\n".join(lines))
    sys.exit(len(partial) != 2 or 0 in partial or differ is None or differ[1] != "0")


if __name__ == "__main__":
    main()
