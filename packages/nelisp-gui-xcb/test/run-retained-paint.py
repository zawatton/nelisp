#!/usr/bin/env python3
"""Compare retained paints with full repaints, key by key, in rows of their own height.

run-retained-paint.py EDITOR

Each case types keys through the command loop and compares the screen as
painted with the screen after a forced full repaint.  Fails when more keys
differ than the case allows.  While typing, the retained paint keeps the
scroll-bar slider when its ends move less than 0.25 px; GTK can still round
one end to the next pixel, which a full repaint shows.  The allowances cover
those keys.  Needs xvfb-run and xwd.
"""
import runpy
import struct
import subprocess
import sys
import tempfile
from pathlib import Path

HERE = Path(__file__).resolve().parent
LINE_MOTION = runpy.run_path(str(HERE / "run-line-motion.py"))
DOWN = " ".join(["14"] * 28)
MOTION = "14 14 14 6 6 16 5 14 16 16 2"
TYPING = "97 98 99 127 14 120 121 127 127 16 122"
# name, keys, headings, keys allowed to differ
CASES = [("Japanese down", DOWN, False, 0), ("headings down", DOWN, True, 0),
         ("Japanese motion", MOTION, False, 0), ("headings motion", MOTION, True, 0),
         ("Japanese typing", TYPING, False, 1), ("headings typing", TYPING, True, 2)]


def pixels(path):
    data = path.read_bytes()
    header, ncolors = struct.unpack(">I", data[0:4])[0], struct.unpack(">I", data[76:80])[0]
    return data[header + 12 * ncolors:]


def run(editor, keys, head):
    with tempfile.TemporaryDirectory() as home:
        out = Path(home) / "out"
        out.touch()
        env = LINE_MOTION["environment"](home, out)
        env["RP_KEYS"] = keys
        if head:
            env["RP_HEAD"] = "1"
        command = [str(Path(editor).resolve()), "-Q", "-l", str(HERE / "retained-paint.el")]
        subprocess.run(["xvfb-run", "-a", "-s", "-screen 0 800x700x24 -noreset"] + command,
                       cwd=home, env=env, timeout=240, stdout=subprocess.DEVNULL,
                       stderr=subprocess.DEVNULL, check=False)
        lines = out.read_text(encoding="utf-8").splitlines()
        if lines[-1:] != ["DONE"]:
            return None, lines[-2:]
        count = int(lines[0].split()[1])
        differ = [k for k in range(count)
                  if pixels(Path(f"{out}.{k:03d}-idle.xwd")) != pixels(Path(f"{out}.{k:03d}-full.xwd"))]
        return count, differ


def main():
    failed = False
    for name, keys, head, allowed in CASES:
        count, differ = run(sys.argv[1], keys, head)
        if count is None:
            print(f"{name}: the probe failed: {differ}")
            failed = True
            continue
        bad = len(differ) > allowed or count != len(keys.split())
        failed |= bad
        print(f"{name}: {len(differ)} of {count} keys differ (allowed {allowed}){' FAIL' if bad else ''}")
    print("retained-paint: FAIL" if failed else "retained-paint: PASS")
    sys.exit(1 if failed else 0)


main()
