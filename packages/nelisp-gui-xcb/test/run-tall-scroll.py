#!/usr/bin/env python3
"""Compare scrolling over rows of different heights with GNU Emacs 31.1.

run-tall-scroll.py EDITOR            compare with the stored results
run-tall-scroll.py EDITOR --record   store the results of GNU Emacs

tall-scroll.el runs each command on its own, tall-session.el runs them one
after another, wrapped-motion.el moves over wrapped Japanese lines and
row-heights.el gives the height of rows by text and face.  Needs xvfb-run.
"""
import runpy
import subprocess
import sys
import tempfile
from pathlib import Path

HERE = Path(__file__).resolve().parent
LINE_MOTION = runpy.run_path(str(HERE / "run-line-motion.py"))


def results(editor, name):
    """Return the lines that NAME.el writes in EDITOR."""
    with tempfile.TemporaryDirectory() as home:
        out = Path(home) / "out"
        out.touch()
        env = LINE_MOTION["environment"](home, out)
        # Without -noreset the server may exit when a client disconnects.
        subprocess.run(["xvfb-run", "-a", "-s", "-screen 0 1280x900x24 -noreset",
                        str(Path(editor).resolve()), "-Q", "-l", str(HERE / f"{name}.el")],
                       cwd=home, env=env, timeout=300, stdout=subprocess.DEVNULL,
                       stderr=subprocess.DEVNULL, check=False)
        lines = out.read_text(encoding="utf-8").splitlines()
    if lines[-1:] != ["DONE"]:
        sys.exit(f"{name}: the probe failed: {lines[-2:]}")
    return lines


def main():
    failed = False
    for name in ("tall-scroll", "tall-session", "wrapped-motion", "row-heights",
                 "minibuffer-root"):
        lines = results(sys.argv[1], name)
        golden = HERE / f"{name}.gnu"
        if sys.argv[2:] == ["--record"]:
            golden.write_text("\n".join(lines) + "\n", encoding="utf-8")
            continue
        expected = golden.read_text(encoding="utf-8").splitlines()
        wrong = [(a, b) for a, b in zip(expected, lines) if a != b]
        for a, b in wrong[:8]:
            print(f"GNU  {a}\nhere {b}")
        print(f"{name}: {len(expected) - len(wrong)} of {len(expected)} lines equal,"
              f" {len(lines)} written")
        failed = failed or bool(wrong) or len(lines) != len(expected)
    sys.exit(failed)


if __name__ == "__main__":
    main()
