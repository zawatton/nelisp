#!/usr/bin/env python3
"""Compare C-n and C-p with GNU Emacs 31.1, key by key, in a GUI or a terminal.

run-line-motion.py gui|tty EDITOR            compare with the stored results
run-line-motion.py gui|tty EDITOR --record   store the results of GNU Emacs

The GUI needs xvfb-run.  Three cases with wide characters are left out there:
their columns depend on the advance of the font.
"""
import fcntl
import os
import pty
import select
import signal
import struct
import subprocess
import sys
import tempfile
import termios
import time
from pathlib import Path

HERE = Path(__file__).resolve().parent
FONT_CASES = {"goal-wide", "goal-wide-odd", "wide-eol"}
LIMIT = 120


def environment(home, out):
    env = {"PATH": os.environ["PATH"], "HOME": home, "TMPDIR": home,
           "XDG_RUNTIME_DIR": home, "TERM": "xterm-256color",
           "LANG": "C.UTF-8", "WL_OUT": str(out)}
    if "NELISP_GNU_LISP" in os.environ:
        env["NELISP_GNU_LISP"] = os.environ["NELISP_GNU_LISP"]
    return env


def run_tty(command, home, env):
    pid, fd = pty.fork()
    if pid == 0:
        os.chdir(home)
        # The parent sets the window size first.
        time.sleep(0.3)
        os.execvpe(command[0], command, env)
    fcntl.ioctl(fd, termios.TIOCSWINSZ, struct.pack("HHHH", 24, 80, 0, 0))
    end = time.time() + LIMIT
    while time.time() < end:
        if select.select([fd], [], [], 1)[0]:
            try:
                if not os.read(fd, 65536):
                    break
            except OSError:
                break
    else:
        os.kill(pid, signal.SIGKILL)
    os.waitpid(pid, 0)


def main():
    mode, editor = sys.argv[1:3]
    record = sys.argv[3:] == ["--record"]
    golden = HERE / f"line-motion-keys.{mode}.gnu"
    with tempfile.TemporaryDirectory() as home:
        out = Path(home) / "out"
        out.touch()
        env = environment(home, out)
        command = [str(Path(editor).resolve()), "-Q", "-l",
                   str(HERE / "line-motion-keys.el")]
        if mode == "tty":
            run_tty(command[:1] + ["-nw"] + command[1:], home, env)
        else:
            subprocess.run(["xvfb-run", "-a", "-s", "-screen 0 1280x900x24"]
                           + command, cwd=home, env=env, timeout=LIMIT,
                           stdout=subprocess.DEVNULL,
                           stderr=subprocess.DEVNULL, check=False)
        lines = out.read_text(encoding="utf-8").splitlines()
    if lines[-1:] != ["DONE"]:
        sys.exit(f"{mode}: the probe did not finish: {lines[-1:]}")
    if mode == "gui":
        lines = [x for x in lines if x.split()[0] not in FONT_CASES]
    if record:
        golden.write_text("\n".join(lines) + "\n", encoding="utf-8")
        return
    expected = golden.read_text(encoding="utf-8").splitlines()
    wrong = [(a, b) for a, b in zip(expected, lines) if a != b]
    for a, b in wrong[:5]:
        print(f"GNU  {a}\nhere {b}")
    equal = len(expected) - len(wrong)
    print(f"{mode}: {equal} of {len(expected)} lines equal, {len(lines)} written")
    sys.exit(bool(wrong) or len(lines) != len(expected))


if __name__ == "__main__":
    main()
