#!/usr/bin/env python3
"""Compare a terminal session of the runtime with GNU Emacs's.

test/NAME.el is loaded by both editors (-Q -nw) on an 80x24 pty.  It may
write lines to the file in $TTY_OUT and may carry these header comments:

  ;; tty-keys: ["\\u001b[15~", "\\u0018\\u0003"]   keys to send, one per step
  ;; tty-rows: [0, 3]                            screen rows to record

After the start and after each step the recorded rows and the cursor are
taken from the screen.  test/NAME.gnu holds what GNU Emacs gives; refresh
it with --gnu PATH-TO-A-TERMINAL-EMACS --write.
"""
import argparse
import difflib
import fcntl
import importlib.util
import json
import os
from pathlib import Path
import pty
import re
import select
import signal
import struct
import sys
import tempfile
import termios
import time

ROOT = Path(__file__).resolve().parents[1]
spec = importlib.util.spec_from_file_location('layout', ROOT / 'tools/redisplay-layout-parity.py')
layout = importlib.util.module_from_spec(spec)
spec.loader.exec_module(layout)


def header(source, name, default):
    found = re.search(r'^;; %s: (.*)$' % name, source, re.M)
    return json.loads(found.group(1)) if found else default


def capture(argv, env, keys, rows, out, quiet, start_timeout):
    """Run ARGV, send KEYS, return the lines recorded from the screen."""
    pid, master = pty.fork()
    if pid == 0:
        fcntl.ioctl(0, termios.TIOCSWINSZ, struct.pack('HHHH', 24, 80, 0, 0))
        os.execve(argv[0], argv, env)
    screen = layout.Screen(80, 24)

    def settle(limit, done=lambda: True):
        deadline, last = time.monotonic() + limit, time.monotonic()
        while time.monotonic() < deadline:
            ready, _, _ = select.select([master], [], [], 0.05)
            if ready:
                try:
                    data = os.read(master, 65536)
                except OSError:
                    return False
                if not data:
                    return False
                screen.feed(data)
                last = time.monotonic()
            elif time.monotonic() - last >= quiet and done():
                return True
        return False

    def record(label):
        lines.append('== ' + label)
        for index in rows:
            lines.append('|' + ''.join(cell[0] for cell in screen.grid[index]).rstrip())
        lines.append('cursor %d %d' % (screen.col, screen.row))

    lines = []
    try:
        if not settle(start_timeout, out.exists):
            lines.append('!! no start: the test wrote no TTY_OUT')
        record('start')
        for number, key in enumerate(keys, 1):
            os.write(master, key.encode())
            settle(10)
            record('step %d %s' % (number, json.dumps(key)))
    finally:
        try:
            os.kill(pid, signal.SIGKILL)
            os.waitpid(pid, 0)
        except (ProcessLookupError, ChildProcessError):
            pass
        os.close(master)
    if out.exists():
        lines.append('== TTY_OUT')
        lines.extend(out.read_text().splitlines())
    return lines


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('names', nargs='+', help='test names, as in test/NAME.el')
    parser.add_argument('--binary', default=str(ROOT / 'target/nelisp'))
    parser.add_argument('--gnu', help='run this terminal-capable GNU Emacs instead of the runtime')
    parser.add_argument('--write', action='store_true', help='write test/NAME.gnu (with --gnu)')
    parser.add_argument('--quiet', type=float, default=1.0, help='seconds without output that end a step')
    args = parser.parse_args()
    if args.write and not args.gnu:
        parser.error('--write needs --gnu')
    failed = 0
    for name in args.names:
        source = ROOT / 'test' / (name + '.el')
        text = source.read_text()
        keys = header(text, 'tty-keys', [])
        rows = header(text, 'tty-rows', list(range(24)))
        with tempfile.TemporaryDirectory(prefix='tty-compare-') as temporary:
            out = Path(temporary) / 'out'
            env = dict(os.environ, HOME=temporary, TERM='xterm-256color', TTY_OUT=str(out),
                       LANG='C.UTF-8', LC_ALL='C.UTF-8', NELISP_BIN=args.binary)
            env.pop('COLUMNS', None)
            env.pop('LINES', None)
            editor = args.gnu if args.gnu else str(ROOT / 'bin/nemacs-nw')
            editor = str(Path(editor).resolve())
            lines = capture([editor, '-Q', '-nw', '-l', str(source)], env, keys, rows, out,
                            args.quiet, 60)
        got = '\n'.join(lines) + '\n'
        expected_path = ROOT / 'test' / (name + '.gnu')
        if args.write:
            expected_path.write_text(got)
            print('wrote', expected_path)
            continue
        expected = expected_path.read_text()
        if got == expected:
            print('PASS', name)
        else:
            failed += 1
            print('FAIL', name)
            sys.stdout.writelines(difflib.unified_diff(
                expected.splitlines(True), got.splitlines(True), 'gnu', 'runtime'))
    return 1 if failed else 0


if __name__ == '__main__':
    sys.exit(main())
