#!/usr/bin/env python3
"""Drive a terminal editor in a pseudo terminal: open, type, save, quit.

Checks the saved file, the exit status and that the terminal settings after
the editor are those from before it.  Standard library only, Python 3.8 or
later, so that the python3 of macOS can run it.

  macos-nemacs-nw-pty.py --work DIR [--timeout SECONDS] -- EDITOR [ARG...]

EDITOR is started as `EDITOR ARG... FILE'.
"""
import argparse
import json
import os
from pathlib import Path
import pty
import re
import select
import signal
import struct
import subprocess
import sys
import termios
import time
import fcntl

BEFORE = b"first line\n"
TYPED = b"typed by acceptance"
AFTER = TYPED + b"\n" + BEFORE
ESCAPE = re.compile(rb"\x1b(?:\[[0-?]*[ -/]*[@-~]|\][^\x07\x1b]*(?:\x07|\x1b\\)|[()][0-9A-Za-z]|.)")


def settings(fd):
    """Terminal settings of FD as JSON data."""
    values = termios.tcgetattr(fd)
    # The kernel sets PENDIN by itself when input is left to be reprocessed.
    values[3] &= ~getattr(termios, "PENDIN", 0)
    return values[:6] + [[c if isinstance(c, int) else c.hex() for c in values[6]]]


def session(command, work):
    """In the terminal's session leader: run COMMAND between two readings."""
    # BSD revokes the terminal when its session leader exits, so the settings
    # are read here and not by the parent.
    before = settings(0)
    status = subprocess.call(command)
    (work / "session.json").write_text(json.dumps(
        {"status": status, "before": before, "after": settings(0)}))


class Terminal:
    def __init__(self, command, work, environment):
        self.work, self.raw, self.exited = work, bytearray(), False
        self.pid, self.master = pty.fork()
        if self.pid == 0:
            try:
                fcntl.ioctl(0, termios.TIOCSWINSZ, struct.pack("HHHH", 24, 80, 0, 0))
                os.chdir(str(work))
                os.environ.update(environment)
                session(command, work)
            finally:
                os._exit(0)

    def pump(self, seconds=0.05):
        data = b""
        if select.select([self.master], [], [], seconds)[0]:
            try:
                data = os.read(self.master, 65536)
            except OSError:
                time.sleep(seconds)
            self.raw.extend(data)
        if not self.exited and os.waitpid(self.pid, os.WNOHANG)[0]:
            self.exited = True
        return data

    def until(self, predicate, limit):
        deadline = time.monotonic() + limit
        while True:
            self.pump()
            if predicate():
                return True
            if self.exited or time.monotonic() >= deadline:
                return predicate()

    def quiet(self, seconds=1.5, limit=30):
        """Wait until nothing was written for SECONDS."""
        last, deadline = time.monotonic(), time.monotonic() + limit
        while time.monotonic() < min(last + seconds, deadline) and not self.exited:
            if self.pump():
                last = time.monotonic()

    def send(self, data):
        os.write(self.master, data)

    def screen_text(self):
        return ESCAPE.sub(b"", bytes(self.raw))

    def close(self):
        if not self.exited:
            try:
                os.killpg(self.pid, signal.SIGKILL)
            except OSError:
                os.kill(self.pid, signal.SIGKILL)
            os.waitpid(self.pid, 0)
        os.close(self.master)


def drive(command, work, limit, environment):
    """Run one editing session; return the list of failures."""
    target = work / "edited.txt"
    target.write_bytes(BEFORE)
    result = work / "session.json"
    terminal = Terminal(command + [str(target)], work, environment)
    failures = []
    try:
        if not terminal.until(lambda: BEFORE.strip() in terminal.screen_text(), limit):
            return ["the file was not shown" + (" (the editor exited)" if terminal.exited else "")]
        terminal.quiet()
        try:
            flags = termios.tcgetattr(terminal.master)[3]
            if flags & (termios.ICANON | termios.ECHO):
                failures.append("the terminal was not in raw mode while editing")
        except termios.error as error:
            print("note: raw mode not observed: %s" % error)
        terminal.send(TYPED + b"\r")
        terminal.quiet()
        terminal.send(b"\x18\x13")
        if not terminal.until(lambda: target.read_bytes() == AFTER, min(limit, 60)):
            failures.append("saved file differs: %r" % target.read_bytes()[:200])
        terminal.quiet()
        terminal.send(b"\x18\x03")
        if not terminal.until(lambda: terminal.exited, min(limit, 60)):
            failures.append("the editor did not quit")
    finally:
        terminal.close()
        (work / "terminal.raw").write_bytes(bytes(terminal.raw))
    if not result.exists():
        failures.append("no exit status and terminal settings were recorded")
        return failures
    record = json.loads(result.read_text())
    if record["status"] != 0:
        failures.append("exit status %d" % record["status"])
    if record["before"] != record["after"]:
        failures.append("terminal settings not restored: %r != %r"
                        % (record["after"][:4], record["before"][:4]))
    return failures


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--work", type=Path, required=True)
    parser.add_argument("--timeout", type=float, default=180)
    parser.add_argument("editor", nargs="+")
    args = parser.parse_args()
    work = args.work.resolve()
    (work / "home").mkdir(parents=True, exist_ok=True)
    environment = {"HOME": str(work / "home"), "TERM": "xterm-256color",
                   "LC_ALL": "en_US.UTF-8" if sys.platform == "darwin" else "C.UTF-8",
                   "COLUMNS": "80", "LINES": "24"}
    failures = drive(args.editor, work, args.timeout, environment)
    for failure in failures:
        print("FAIL: %s" % failure)
    if failures:
        screen = ESCAPE.sub(b" ", (work / "terminal.raw").read_bytes())[-1500:]
        print("--- end of the terminal output\n" + screen.decode("utf-8", "replace"))
    else:
        print("PASS: open, type, save, quit; exit status 0; terminal settings restored")
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(main())
