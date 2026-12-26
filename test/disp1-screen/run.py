#!/usr/bin/env python3
"""Compare the terminal screens of GNU Emacs and the runtime under tmux.

usage: run.py [--root DIR] [--keep DIR] [SCENARIO...]

Each scenario is a .el file next to this script.  Both editors load
common.el and the scenario, and the captured panes are compared row by
row.  GNU's screen is the specification: text, cursor and the attributes of
every cell (--text-only skips the attributes)."""
import argparse
import os
import re
import shlex
import subprocess
import sys
import tempfile
import time
from pathlib import Path

HERE = Path(__file__).resolve().parent


def tmux(*args):
    return subprocess.run(['tmux', '-L', 'disp1', *args], capture_output=True,
                          text=True).stdout


def cells(line, state):
    """Split a captured LINE into (CHAR, ATTRS) cells, updating SGR STATE."""
    out = []
    for params, char in re.findall(r'\x1b\[([0-9;:]*)m|\x1b\][^\x07\x1b]*(?:\x07|\x1b\\)|([^\x1b\x0e\x0f])', line):
        if char:
            out.append((char, ' '.join(f'{k}={v}' if v is not True else k
                                       for k, v in sorted(state.items()))))
            continue
        codes = [int(c or 0) for c in re.split('[;:]', params)]
        while codes:
            c = codes.pop(0)
            if c == 0:
                state.clear()
            elif c in (1, 2, 3, 4, 7, 9):
                state[{1: 'bold', 2: 'dim', 3: 'italic', 4: 'underline',
                       7: 'inverse', 9: 'strike'}[c]] = True
            elif c in (22, 23, 24, 27, 29):
                for k in {22: ('bold', 'dim'), 23: ('italic',), 24: ('underline',),
                          27: ('inverse',), 29: ('strike',)}[c]:
                    state.pop(k, None)
            elif 30 <= c <= 37 or 90 <= c <= 97:
                state['fg'] = c - 30 if c < 90 else c - 82
            elif 40 <= c <= 47 or 100 <= c <= 107:
                state['bg'] = c - 40 if c < 100 else c - 92
            elif c in (38, 48):
                key = 'fg' if c == 38 else 'bg'
                kind = codes.pop(0)
                state[key] = codes.pop(0) if kind == 5 else \
                    '#%02x%02x%02x' % (codes.pop(0), codes.pop(0), codes.pop(0))
            elif c in (39, 49):
                state.pop('fg' if c == 39 else 'bg', None)
    return out


def rows_of(captured):
    """Return the text rows and the per-row attribute runs of CAPTURED."""
    state, texts, runs = {}, [], []
    for line in captured:
        if line.startswith('CURSOR '):
            state.clear()
        row = cells(line, state)
        while row and row[-1] == (' ', ''):
            row.pop()
        texts.append(''.join(c for c, _ in row))
        spans = []
        for i, (_, attrs) in enumerate(row):
            if spans and spans[-1][2] == attrs:
                spans[-1][1] = i + 1
            elif attrs:
                spans.append([i, i + 1, attrs])
        runs.append(' '.join(f'{a}-{b}[{attrs}]' for a, b, attrs in spans))
    return texts, runs


def screen(command, env, wait, settle):
    tmux('kill-server')
    env_args = ' '.join(f'{k}={shlex.quote(v)}' for k, v in env.items())
    tmux('new-session', '-d', '-s', 's', '-x', '80', '-y', '24',
         f'env {env_args} {command}; sleep 60')
    end = time.monotonic() + wait
    # Start the scenario when the editor shows its first mode line.
    while time.monotonic() < end and '-UU' not in tmux('capture-pane', '-p', '-t', 's'):
        time.sleep(0.5)
    time.sleep(1)
    tmux('send-keys', '-t', 's', 'C-c', 'd')
    time.sleep(1)
    last, same = None, 0
    while time.monotonic() < end:
        time.sleep(0.5)
        pane = tmux('capture-pane', '-p', '-e', '-N', '-t', 's')
        cursor = tmux('display-message', '-p', '-t', 's',
                      '#{cursor_x} #{cursor_y}').strip()
        lines = pane.split('\n')
        # Drop trailing rows that show nothing, colored or not.
        while lines and not cells(lines[-1], {}) or \
                lines and all(c == (' ', '') for c in cells(lines[-1], {})):
            lines.pop()
        now = '\n'.join(lines) + '\nCURSOR ' + cursor
        same = same + 1 if now == last else 0
        last = now
        if same * 0.5 >= settle and pane.strip():
            break
    tmux('kill-server')
    return last.split('\n')


def main():
    p = argparse.ArgumentParser()
    p.add_argument('--root', type=Path, default=HERE.parent.parent)
    p.add_argument('--keep', type=Path)
    p.add_argument('--settle', type=float, default=4.0)
    p.add_argument('--text-only', action='store_true')
    p.add_argument('scenarios', nargs='*')
    a = p.parse_args()
    root = a.root.resolve()
    names = a.scenarios or sorted(f.stem for f in HERE.glob('*.el') if f.stem != 'common')
    keep = a.keep or Path(tempfile.mkdtemp(prefix='disp1-'))
    keep.mkdir(parents=True, exist_ok=True)
    failed = 0
    for name in names:
        load = f'-l {HERE / "common.el"}'
        results = {}
        for tag, command in (('gnu', f'emacs -Q -nw {load}'),
                             ('rt', f'{root / "bin" / "nemacs-nw"} -Q {load}')):
            home = keep / f'home-{tag}'
            home.mkdir(exist_ok=True)
            env = dict(HOME=str(home), LANG='C.UTF-8', LC_ALL='C.UTF-8', TERM='screen-256color',
                       DISP1_SCENARIO=str(HERE / (name + '.el')),
                       DISP1_PATCH='')
            if tag == 'rt':
                env.update({k: os.environ[k] for k in ('NEMACS_NELISP', 'DISP1_PATCH')
                            if k in os.environ})
            results[tag] = screen(command, env, 90, a.settle)
            (keep / f'{name}.{tag}').write_text('\n'.join(results[tag]) + '\n')
        (gnu, gnu_runs), (rt, rt_runs) = (rows_of(results[t]) for t in ('gnu', 'rt'))
        rows = max(len(gnu), len(rt))
        for part in (gnu, rt, gnu_runs, rt_runs):
            part += [''] * (rows - len(part))
        differ = [i for i in range(rows) if gnu[i].rstrip() != rt[i].rstrip()]
        faces = [] if a.text_only else \
            [i for i in range(rows) if gnu_runs[i] != rt_runs[i]]
        failed += bool(differ or faces)
        status = 'same' if not (differ or faces) else \
            f'{len(differ)} rows differ, {len(faces)} in attributes'
        print(f'{name}: {status}')
        for i in differ:
            print(f'  {i:2} gnu|{gnu[i]}\n  {i:2}  rt|{rt[i]}')
        for i in faces:
            print(f'  {i:2} gnu:{gnu_runs[i]}\n  {i:2}  rt:{rt_runs[i]}')
    print(f'SCENARIOS={len(names)} SAME={len(names) - failed} screens in {keep}')
    return 1 if failed else 0


if __name__ == '__main__':
    sys.exit(main())
