#!/usr/bin/env python3
"""Compare the height of the GUI mini-window with GNU Emacs 31.1.

run-mini-window.py EDITOR             compare with mini-window.gnu
run-mini-window.py EDITOR --record    store the results of GNU Emacs

Presses real keys: long and short messages, commands without a message, motion
and typing after a message, a minibuffer in use; then clicks on the buffer name
in the mode line.  Each runs with three values of `resize-mini-windows'.
Needs xvfb-run and xdotool.
"""
import os
import subprocess
import sys
import tempfile
import time
from pathlib import Path

HERE = Path(__file__).resolve().parent
KEYS = ("F5 F7 F5 F6 F5 F5 Down F5 x F6 F7 F5 F8 BackSpace ctrl+a ctrl+k y Return F7 F5").split()
BOTTOM, ROW = 689, 18  # the middle of the mode line above a one-line mini-window


def tool(*args):
    return subprocess.run(["xdotool", *map(str, args)], capture_output=True,
                          text=True, check=False).stdout.split()


def read(state):
    """Return rows, depth and buffer; the editor may be writing the file."""
    for _ in range(50):
        fields = state.read_text().split(" ", 2) if state.exists() else []
        if len(fields) == 3:
            return fields
        time.sleep(0.02)
    raise SystemExit("mini-window: the editor wrote no state")


def steps(editor, policy):
    with tempfile.TemporaryDirectory() as home:
        state = Path(home) / "state"
        env = dict(os.environ, HOME=home, TMPDIR=home, XDG_RUNTIME_DIR=home,
                   STATE=str(state), POLICY=policy)
        process = subprocess.Popen([editor, "-Q", "-l", str(HERE / "mini-window.el")],
                                   cwd=home, env=env, stdin=subprocess.DEVNULL,
                                   stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
        try:
            end = time.time() + 60
            while time.time() < end and process.poll() is None and not state.exists():
                time.sleep(0.2)
            window = tool("search", "--onlyvisible", "--name", "GNU Emacs")
            if not window or not state.exists():
                return [f"{policy}: no window"]
            tool("windowfocus", "--sync", window[0])
            time.sleep(0.5)
            lines = []
            for key in KEYS + ["click", "click"]:
                if key == "click":
                    rows = int(read(state)[0])
                    tool("mousemove", "--window", window[0], 120, BOTTOM - ROW * (rows - 1),
                         "click", 1)
                else:
                    tool("key", "--clearmodifiers", key)
                time.sleep(0.9)
                rows, depth, buffer = read(state)
                lines.append(f"{policy} {key}: rows {rows} depth {depth} buffer {buffer}")
            return lines
        finally:
            process.kill()
            process.wait()


def main():
    if "INSIDE" not in os.environ:
        return subprocess.run(["xvfb-run", "-a", "-s", "-screen 0 1280x900x24",
                               sys.executable, "-I", __file__, *sys.argv[1:]],
                              env=dict(os.environ, INSIDE="1"), check=False).returncode
    editor = str(Path(sys.argv[1]).resolve())
    lines = [line for policy in ("grow-only", "t", "nil") for line in steps(editor, policy)]
    golden = HERE / "mini-window.gnu"
    if sys.argv[2:] == ["--record"]:
        golden.write_text("\n".join(lines) + "\n")
        return 0
    expected = golden.read_text().splitlines()
    wrong = [(a, b) for a, b in zip(expected, lines) if a != b]
    for a, b in wrong[:12]:
        print(f"GNU  {a}\nhere {b}")
    print(f"mini-window: {len(expected) - len(wrong)} of {len(expected)} steps equal,"
          f" {len(lines)} written")
    return int(bool(wrong) or len(lines) != len(expected))


if __name__ == "__main__":
    sys.exit(main())
