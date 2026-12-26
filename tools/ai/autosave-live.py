#!/usr/bin/env python3
"""Auto-save, lock files and recovery in live terminal sessions, vs GNU.

Runs the same keystrokes in `emacs -nw -Q' and in `bin/nemacs -nw -Q' under
tmux, and prints where their observations differ.  Needs tmux and the
terminal runtime dump (make -f mk/emacs-lib.mk bake-terminal-runtime-dump).

  python3 tools/ai/autosave-live.py [--only NAME] [--keep DIR] [--show]
"""
import argparse
import os
import re
import shutil
import signal
import socket
import subprocess
import sys
import tempfile
import time
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
INIT = """;;; -*- lexical-binding: t -*-
(setq inhibit-startup-screen t auto-save-interval 20 auto-save-timeout 30)
"""
EDITORS = {'gnu': ['emacs', '-nw', '-Q'],
           'nelisp': [str(ROOT / 'bin' / 'nemacs'), '-nw', '-Q']}


def tmux(*args):
    return subprocess.run(['tmux', '-L', 'autosave-live', *args],
                          capture_output=True, text=True).stdout


class World:
    def __init__(self, kind, base, show):
        self.kind, self.show = kind, show
        self.base = base / kind[0]  # equally long paths in both
        self.home, self.work = self.base / 'home', self.base / 'work'
        for d in (self.home / '.emacs.d', self.work):
            d.mkdir(parents=True, exist_ok=True)
        (self.base / 'init.el').write_text(INIT)
        self.lines, self.sessions = [], []

    def note(self, label, value):
        text = repr(value) if not isinstance(value, str) else value
        self.lines.append(f'{label}: {self.norm(text)}')
        if self.show:
            print(f'  [{self.kind}] {self.lines[-1]}', flush=True)

    def norm(self, text):
        text = text.replace(str(self.work), 'WORK').replace(str(self.home), 'HOME')
        text = text.replace(str(self.base), 'BASE').replace(str(ROOT), 'ROOT')
        # A truncated echo keeps the tail of the path, with the editor's directory.
        text = re.sub(r'\.\.\.\S*/[gn]/work/', '...WORK/', text)
        host = socket.gethostname()
        text = text.replace(os.environ.get('USER') or 'root', 'USER')
        text = text.replace(host, 'HOST')
        text = re.sub(r'\(pid \d+\)', '(pid PID)', text)
        text = re.sub(r'HOST\.\d+(:\d+)?', 'HOST.PID:BOOT', text)
        return re.sub(r'saves-\d+-', 'saves-PID-', text)

    # --- sessions
    def start(self, name, *files, extra=()):
        session = f'{self.kind}-{name}'
        tmux('kill-session', '-t', session)
        cmd = ' '.join(f"'{w}'" for w in
                       [*EDITORS[self.kind], '-l', str(self.base / 'init.el'),
                        *extra, *files])
        tmux('new-session', '-d', '-s', session, '-x', '100', '-y', '30',
             f"cd '{self.work}' && HOME='{self.home}' LANG=C.UTF-8 TERM=xterm "
             f"exec {cmd} 2>'{self.base}/{name}.err'")
        tmux('set-option', '-t', session, 'remain-on-exit', 'on')
        self.sessions.append(session)
        self.wait(session, r'F1|--', 60)
        time.sleep(1.5)
        return session

    def pid(self, s):
        return int(tmux('display-message', '-p', '-t', s, '#{pane_pid}').strip())

    def screen(self, s):
        return tmux('capture-pane', '-p', '-t', s).rstrip('\n')

    def echo(self, s):
        """The echo area: what follows the last mode line."""
        lines = self.screen(s).split('\n')
        last = max((i for i, l in enumerate(lines)
                    if re.match(r'^-[^ ]{2,}-', l)), default=-1)
        return ' '.join(l.rstrip() for l in lines[last + 1:]).strip()

    def buffer(self, s):
        """Text of the top window."""
        out = []
        for line in self.screen(s).split('\n')[1:]:
            if re.match(r'^-[^ ]{2,}-', line):
                break
            out.append(line.rstrip())
        while out and not out[-1]:
            out.pop()
        return '\\n'.join(out)

    def mode_flags(self, s):
        for line in self.screen(s).split('\n'):
            match = re.match(r'^-[^ :]*:(..)', line)
            if match:
                return match.group(1)
        return '?'

    def wait(self, s, pattern, seconds=20):
        end = time.time() + seconds
        while time.time() < end:
            if re.search(pattern, self.screen(s)):
                return True
            time.sleep(0.2)
        return False

    def keys(self, s, *keys, pause=0.4):
        for key in keys:
            tmux('send-keys', '-t', s, key)
            time.sleep(0.15)
        time.sleep(pause)

    def type(self, s, text, pause=0.4):
        for ch in text:
            tmux('send-keys', '-t', s, '-l', ch)
            time.sleep(0.03)
        time.sleep(pause)

    def command(self, s, name, pause=1.0):
        self.keys(s, 'M-x', pause=0.6)
        self.type(s, name)
        self.keys(s, 'Enter', pause=pause)

    def kill(self, s, sig):
        os.kill(self.pid(s), sig)
        time.sleep(3)

    def quit(self, s):
        tmux('kill-session', '-t', s)

    # --- the file system
    def files(self):
        out = []
        for p in sorted(self.work.iterdir()):
            if p.is_symlink():
                out.append(f'{p.name} -> {os.readlink(p)}')
            elif p.is_file():
                out.append(f'{p.name}={p.read_bytes().decode("utf-8", "replace")!r}')
        return out

    def lists(self):
        d = self.home / '.emacs.d' / 'auto-save-list'
        if not d.exists():
            return []
        return [(p.name, p.read_text(errors='replace'))
                for p in sorted(d.iterdir()) if p.is_file()]

    def put(self, name, text):
        (self.work / name).write_text(text)

    def clear(self):
        for s in self.sessions:
            self.quit(s)
        self.sessions = []
        for d in (self.work, self.home / '.emacs.d'):
            shutil.rmtree(d, ignore_errors=True)
            d.mkdir(parents=True, exist_ok=True)


# --- scenarios -----------------------------------------------------------

def by_keystrokes(w):
    w.put('f.txt', 'one\n')
    s = w.start('a', 'f.txt')
    w.type(s, 'abc')
    w.note('lock after first edit', w.files())
    w.type(s, 'defghijklmnopqrstuvwxyz', pause=1.5)
    saved = [f for f in w.files() if f.startswith('#')]
    w.note('auto-saved by keystrokes', bool(saved))
    w.note('flags', w.mode_flags(s))
    w.keys(s, 'C-x', 'C-s', pause=1.5)
    w.note('files after save', w.files())
    w.note('echo after save', w.echo(s))


def by_idle(w):
    w.put('f.txt', 'one\n')
    s = w.start('a', 'f.txt', extra=['--eval', '(setq auto-save-timeout 3)'])
    w.type(s, 'idle', pause=0.5)
    w.note('before idle', w.files())
    time.sleep(5)
    w.note('after idle', w.files())
    w.note('echo', w.echo(s))


def sigkill_recover(w):
    w.put('f.txt', 'one\n')
    s = w.start('a', 'f.txt')
    w.type(s, 'kept text that was auto saved ', pause=1.5)
    w.kill(s, signal.SIGKILL)
    w.note('after SIGKILL', w.files())
    w.note('session list', w.lists())
    w.quit(s)
    s = w.start('b', 'f.txt')
    w.note('echo on revisit', w.echo(s))
    w.note('buffer on revisit', w.buffer(s))
    w.command(s, 'recover-this-file', pause=2.0)
    w.note('recover prompt', w.echo(s))
    w.note('recover listing', re.sub(r'[A-Z][a-z]{2} +\d+ +[\d:]+', 'TIME', w.buffer(s)))
    w.type(s, 'yes')
    w.keys(s, 'Enter', pause=2.0)
    w.note('buffer after recover', w.buffer(s))
    w.note('flags after recover', w.mode_flags(s))
    w.note('echo after recover', w.echo(s))
    w.keys(s, 'C-x', 'C-s', pause=2.0)
    w.note('echo after save', w.echo(s))
    w.note('files after save', w.files())


def sighup(w):
    w.put('f.txt', 'one\n')
    s = w.start('a', 'f.txt')
    w.type(s, 'hup ', pause=1.0)
    w.note('before SIGHUP', w.files())
    w.kill(s, signal.SIGHUP)
    w.note('after SIGHUP', w.files())
    w.note('session list', w.lists())


def recover_session(w):
    w.put('f.txt', 'one\n')
    w.put('g.txt', 'two\n')
    s = w.start('a', 'f.txt')
    w.type(s, 'first ', pause=0.3)
    w.keys(s, 'C-x', 'C-f', pause=0.6)
    w.type(s, 'g.txt')
    w.keys(s, 'Enter', pause=1.0)
    w.type(s, 'second file text here ', pause=1.5)
    w.kill(s, signal.SIGKILL)
    w.note('after kill', w.files())
    w.note('session list', w.lists())
    w.quit(s)
    # Without this GNU may write an empty list file for the recovering
    # session itself, depending on how many terminal events it has read.
    s = w.start('b', extra=['--eval', '(setq auto-save-interval 0 auto-save-timeout 0)'])
    w.command(s, 'recover-session', pause=2.5)
    w.note('recover-session echo', w.echo(s))
    listed = re.findall(r'\.saves-\d+-\S*', w.screen(s))
    w.note('listed sessions', len(listed))
    w.keys(s, 'C-c', 'C-c', pause=2.5)
    w.note('session prompt', w.echo(s))
    w.note('session screen', re.sub(r'[A-Z][a-z]{2} +\d+ +[\d:]+', 'TIME', w.buffer(s)))
    w.type(s, 'yes')
    w.keys(s, 'Enter', pause=2.5)
    w.note('session next prompt', w.echo(s))
    w.note('files', w.files())


def locked_by_other(w, answer):
    w.put('f.txt', 'one\n')
    a = w.start('a', 'f.txt')
    w.type(a, 'A', pause=1.0)
    w.note('lock of first', w.files())
    b = w.start('b', 'f.txt')
    w.note('echo on visit', w.echo(b))
    w.type(b, 'B', pause=2.0)
    w.note('question', w.echo(b))
    w.keys(b, answer, pause=2.0)
    w.note(f'after {answer}: echo', w.echo(b))
    w.note(f'after {answer}: buffer', w.buffer(b))
    holder = [f for f in w.files() if f.startswith('.#')]
    owner = 'none'
    if holder:
        pid = re.search(r'\.(\d+)(?::|$)', holder[0])
        if pid:
            owner = ('first' if int(pid.group(1)) == w.pid(a) else
                     'second' if int(pid.group(1)) == w.pid(b) else 'other')
    w.note(f'after {answer}: lock owner', owner)


def lock_steal(w):
    locked_by_other(w, 's')


def lock_proceed(w):
    locked_by_other(w, 'p')


def lock_quit(w):
    locked_by_other(w, 'q')


def delete_auto_save(w):
    w.put('f.txt', 'one\n')
    s = w.start('a', 'f.txt', extra=['--eval', '(setq delete-auto-save-files nil)'])
    w.type(s, 'keep the auto save file ', pause=1.5)
    w.keys(s, 'C-x', 'C-s', pause=1.5)
    w.note('delete-auto-save-files nil', [f.split('=')[0] for f in w.files()])


def no_file_buffer(w):
    s = w.start('a')
    w.command(s, 'auto-save-mode', pause=1.5)
    w.note('echo', w.echo(s))
    w.type(s, 'scratch text long enough to save ', pause=2.0)
    # make-temp-name suffixes differ in form; only the shape is compared.
    names = [re.sub(r'#[A-Za-z0-9_+-]+#(?==)', '#RANDOM#', f) for f in w.files()]
    w.note('files', [re.sub(r"=.*", '', f) for f in names])
    w.note('contains text', any('scratch text' in f for f in w.files()))


SCENARIOS = [by_keystrokes, by_idle, sigkill_recover, sighup, recover_session,
             lock_steal, lock_proceed, lock_quit, delete_auto_save,
             no_file_buffer]


def main():
    parser = argparse.ArgumentParser(description=__doc__.split('\n')[0])
    parser.add_argument('--only', action='append', default=[])
    parser.add_argument('--keep', type=Path)
    parser.add_argument('--show', action='store_true')
    args = parser.parse_args()
    base = args.keep or Path(tempfile.mkdtemp(prefix='autosave-live-'))
    differing = 0
    for scenario in SCENARIOS:
        name = scenario.__name__
        if args.only and name not in args.only:
            continue
        results = {}
        for kind in EDITORS:
            world = World(kind, base, args.show)
            world.clear()
            try:
                scenario(world)
            except Exception as error:  # report, keep going
                world.note('driver error', f'{type(error).__name__}: {error}')
            for s in world.sessions:
                world.quit(s)
            results[kind] = world.lines
        gnu, ours = results['gnu'], results['nelisp']
        bad = [(g, o) for g, o in zip(gnu, ours) if g != o]
        bad += [(g, '<missing>') for g in gnu[len(ours):]]
        differing += len(bad)
        print(f'{name}: {len(gnu)} observations, {len(bad)} differ', flush=True)
        for g, o in bad:
            print(f'  GNU    {g}\n  NeLisp {o}')
    tmux('kill-server')
    if not args.keep:
        shutil.rmtree(base, ignore_errors=True)
    print(f'autosave-live: {differing} differing observations')
    return 1 if differing else 0


if __name__ == '__main__':
    sys.exit(main())
