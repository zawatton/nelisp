#!/usr/bin/env python3
"""Drag the scroll-bar thumb with real pointer events in a GUI frame.

run-scrollbar-drag.py EDITOR

For a .txt and a .el file, once in one jump and once in 30 steps, the last
paint must start below the first line and at the point of the dragged window.
Then one buffer is shown in two windows and the thumb of the window that is not
selected is dragged: that window must scroll and stay, and the selected window
must keep its start and point, as in GNU Emacs.
Needs xvfb-run and xdotool.
"""
import os
import re
import subprocess
import sys
import tempfile
import time
from pathlib import Path

X, TOP, BOTTOM = 744, 80, 380
# The thumbs of the two windows of a split default frame start near these rows.
UPPER, LOWER = 80, 384
SPLIT = """;;; -*- lexical-binding: t -*-
(run-with-timer 1 nil (lambda ()
  (let* ((upper (selected-window)) (lower (split-window-below)))
    (select-window (if (equal (getenv "DRAG") "lower") upper lower))
    (goto-char 30)
    (run-with-timer 0.5 0.3 (lambda ()
      (write-region (format "%d %d %d %d" (window-start upper) (window-point upper)
                            (window-start lower) (window-point lower))
                    nil (getenv "STATE") nil 'quiet))))))
"""


def tool(*args):
    return subprocess.run(["xdotool", *map(str, args)], capture_output=True,
                          text=True, check=False).stdout.split()


def drag(editor, name, steps, split=None):
    with tempfile.TemporaryDirectory() as home:
        path, log = Path(home) / name, Path(home) / "stdout"
        path.write_text("".join(f"line {i} of text\n" for i in range(1, 101)))
        state, script = Path(home) / "state", Path(home) / "split.el"
        script.write_text(SPLIT)
        env = dict(os.environ, HOME=home, TMPDIR=home, XDG_RUNTIME_DIR=home,
                   STATE=str(state), DRAG=split or "")
        extra = ["-l", str(script)] if split else []
        top = {None: TOP, "upper": UPPER, "lower": LOWER}[split]
        length = 100 if split else BOTTOM - TOP
        with log.open("wb") as out:
            process = subprocess.Popen([editor, "-Q", str(path), *extra], cwd=home, env=env,
                                       stdin=subprocess.DEVNULL, stdout=out,
                                       stderr=subprocess.DEVNULL)
        try:
            window, end = None, time.time() + 30
            while time.time() < end and process.poll() is None:
                window = tool("search", "--onlyvisible", "--name", " - GNU Emacs at ")
                if window and b"GUI-READY|" in log.read_bytes():
                    break
                time.sleep(0.15)
            if not window:
                return "no window"
            tool("windowfocus", "--sync", window[0])
            time.sleep(0.8)
            while split and time.time() < end and not state.exists():
                time.sleep(0.1)
            tool("mousemove", "--window", window[0], X, top)
            time.sleep(0.2)
            tool("mousedown", 1)
            for i in range(1, steps + 1):
                tool("mousemove", "--window", window[0], X,
                     top + length * i // steps)
                time.sleep(0.04)
            time.sleep(0.4)
            tool("mouseup", 1)
            time.sleep(1.5)
            if split:
                return (split_problem(split, state.read_text()) if state.exists()
                        else "the split script did not run")
            paints = re.findall(rb"^GUI-PAINT\|.*", log.read_bytes(), re.M)
        finally:
            process.kill()
            process.wait()
    last = paints[-1].decode() if paints else ""
    found = dict(re.findall(r"\|(start|point)=(\d+)", last))
    start, point = int(found.get("start", 0)), int(found.get("point", 0))
    return None if start > 1 and point >= start else f"start={start} point={point}"


def split_problem(dragged, text):
    upper, lower = text.split()[:2], text.split()[2:]
    moved, kept = (upper, lower) if dragged == "upper" else (lower, upper)
    good = (int(moved[0]) > 1 and int(moved[1]) >= int(moved[0])
            and kept == ["1", "30"])
    return None if good else f"upper {upper} lower {lower}"


def main():
    if "--inside" not in sys.argv:
        sys.exit(subprocess.run(
            ["timeout", "200", "xvfb-run", "-a", "-s", "-screen 0 1280x900x24",
             sys.executable, __file__, str(Path(sys.argv[1]).resolve()),
             "--inside"], check=False).returncode)
    failed = 0
    for name in ("drag.txt", "drag.el"):
        for steps in (1, 30):
            problem = drag(sys.argv[1], name, steps)
            failed += bool(problem)
            print(f"{name} in {steps} steps: {problem or 'scrolled'}", flush=True)
    for split in ("lower", "upper"):
        problem = drag(sys.argv[1], "drag.txt", 10, split)
        failed += bool(problem)
        print(f"unselected {split} window: {problem or 'scrolled'}", flush=True)
    print(f"scrollbar-drag: {'FAIL' if failed else 'PASS'}, {failed} of 6 bad")
    sys.exit(bool(failed))


if __name__ == "__main__":
    main()
