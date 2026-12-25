#!/usr/bin/env python3
"""Compare where the letters of taller rows lie with GNU Emacs 31.1.

run-tall-ink.py EDITOR            compare with tall-ink.gnu
run-tall-ink.py EDITOR --record   store the results of GNU Emacs

A line gives the first and last pixel row of a band of letters.
Needs xvfb-run, ImageMagick and a Japanese font.
"""
import re
import runpy
import subprocess
import sys
import tempfile
from pathlib import Path

HERE = Path(__file__).resolve().parent
LINE_MOTION = runpy.run_path(str(HERE / "run-line-motion.py"))


def bands(picture, left, top, width=200, height=500):
    """Return the pixel rows with ink in PICTURE as "FIRST LAST" lines."""
    grey = subprocess.run(["convert", picture, "-crop", f"{width}x{height}+{left}+{top}", "+repage",
                           "-colorspace", "Gray", "-depth", "8", "gray:-"],
                          stdout=subprocess.PIPE, check=True).stdout
    found, start = [], None
    for y in range(height + 1):
        ink = y < height and min(grey[y * width:(y + 1) * width]) < 128
        if ink and start is None:
            start = y
        elif not ink and start is not None:
            found.append(f"{start} {y - 1}")
            start = None
    return found


def main():
    editor = sys.argv[1]
    golden = HERE / "tall-ink.gnu"
    with tempfile.TemporaryDirectory() as home:
        out = Path(home) / "out"
        out.touch()
        env = LINE_MOTION["environment"](home, out)
        command = [str(Path(editor).resolve()), "-Q", "-l",
                   str(HERE / "tall-ink.el")]
        subprocess.run(["xvfb-run", "-a", "-s", "-screen 0 1280x900x24"]
                       + command, cwd=home, env=env, timeout=120,
                       stdout=subprocess.DEVNULL,
                       stderr=subprocess.DEVNULL, check=False)
        lines = out.read_text(encoding="utf-8").splitlines()
        if lines[-1:] != ["DONE"]:
            sys.exit(f"tall-ink: the probe failed: {lines[-2:]}")
        lines = bands(f"{out}.png", *map(int, re.findall(r"\d+", lines[0])[:2]))
    if sys.argv[2:] == ["--record"]:
        golden.write_text("\n".join(lines) + "\n", encoding="utf-8")
        return
    expected = golden.read_text(encoding="utf-8").splitlines()
    wrong = [(a, b) for a, b in zip(expected, lines) if a != b]
    for a, b in wrong[:8]:
        print(f"GNU  {a}\nhere {b}")
    equal = len(expected) - len(wrong)
    print(f"tall-ink: {equal} of {len(expected)} lines equal, {len(lines)} written")
    sys.exit(bool(wrong) or len(lines) != len(expected))


if __name__ == "__main__":
    main()
