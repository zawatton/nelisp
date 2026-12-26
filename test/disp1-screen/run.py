#!/usr/bin/env python3
"""Compare the terminal screens of GNU Emacs and the runtime under tmux.

usage: run.py [--root DIR] [--keep DIR] [SCENARIO...]

Each scenario is a .el file next to this script.  Both editors load
common.el and the scenario, and the captured panes are compared row by
row.  GNU's screen is the specification."""
import argparse
import os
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
        pane = tmux('capture-pane', '-p', '-t', 's')
        cursor = tmux('display-message', '-p', '-t', 's',
                      '#{cursor_x} #{cursor_y}').strip()
        now = pane.rstrip('\n') + '\nCURSOR ' + cursor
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
        gnu, rt = results['gnu'], results['rt']
        rows = max(len(gnu), len(rt))
        gnu += [''] * (rows - len(gnu))
        rt += [''] * (rows - len(rt))
        differ = [i for i in range(rows) if gnu[i].rstrip() != rt[i].rstrip()]
        failed += bool(differ)
        print(f'{name}: {"same" if not differ else f"{len(differ)} rows differ"}')
        for i in differ:
            print(f'  {i:2} gnu|{gnu[i]}\n  {i:2}  rt|{rt[i]}')
    print(f'SCENARIOS={len(names)} SAME={len(names) - failed} screens in {keep}')
    return 1 if failed else 0


if __name__ == '__main__':
    sys.exit(main())
