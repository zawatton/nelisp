#!/usr/bin/env python3
"""Measure hook-to-timer latency under Xvfb; never write into input trees.

Repeat --engine NAME ROOT PIN for NeLisp engines. ROOT must be a full tree;
PIN supplies target/nelisp, build/nemacs-runtime.dump and optional gui/.
GNU is measured with --gnu. Evidence and isolated homes live in --output.
Reject stale redisplay bytecode: otherwise startup silently loads source,
charging first-call FX compilation to the first timer.
"""
import argparse
import hashlib
import json
import os
from pathlib import Path
import resource
import subprocess

ROOT = Path(__file__).resolve().parents[2]


def identity(path):
    return dict(path=str(path), sha256=hashlib.sha256(path.read_bytes()).hexdigest(),
                bytes=path.stat().st_size, mtime_ns=path.stat().st_mtime_ns)


def validate(root):
    source = root / 'packages/emacs-lib-core/src/emacs-redisplay.el'
    bytecode = root / 'build/nemacs-bootstrap.el.bytecode/packages/emacs-lib-core/src/emacs-redisplay.elc'
    if not source.is_file() or not bytecode.is_file():
        raise ValueError(f'{root}: full tree with redisplay bytecode required')
    if bytecode.stat().st_mtime_ns <= source.stat().st_mtime_ns:
        raise ValueError(f'{bytecode}: stale; startup would reload source')
    return [source, bytecode]


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument('--engine', nargs=3, action='append', default=[], metavar=('NAME', 'ROOT', 'PIN'))
    p.add_argument('--gnu', type=Path)
    p.add_argument('--output', required=True, type=Path)
    p.add_argument('--cpu', required=True, choices=list('45678'))
    p.add_argument('--runs', type=int, default=5)
    p.add_argument('--max-delay', type=float, help='fail if any measured delay exceeds this bound')
    a = p.parse_args()
    if a.runs < 1 or not (a.engine or a.gnu):
        p.error('positive runs and at least one engine required')
    engines = []
    artifacts = {}
    for name, root, pin in a.engine:
        root, pin = Path(root).resolve(), Path(pin).resolve()
        try:
            files = validate(root)
        except ValueError as error:
            p.error(str(error))
        gui = pin / 'gui/packages/nelisp-gui-xcb/src'
        if not gui.is_dir():
            gui = root / 'packages/nelisp-gui-xcb/src'
        files += [pin / 'target/nelisp', pin / 'build/nemacs-runtime.dump', *gui.glob('*.elc')]
        artifacts[name] = [identity(f) for f in files]
        engines.append((name, root, pin, gui))
    if a.gnu:
        artifacts['gnu'] = [identity(a.gnu.resolve())]
        engines.append(('gnu', ROOT, None, None))
    names = [e[0] for e in engines]
    if len(set(names)) != len(names) or any('/' in n or n in ('', '.', '..') for n in names):
        p.error('engine names must be unique directory basenames')
    resource.setrlimit(resource.RLIMIT_AS, (8388608 * 1024,) * 2)
    out = a.output.resolve()
    out.mkdir(parents=True, exist_ok=False)
    probe = ROOT / 'tools/ai/gui-startup-timer-probe.el'
    artifacts['probe'] = identity(probe)
    (out / 'artifacts.json').write_text(json.dumps(artifacts, indent=2) + '\n')
    rows = []
    for i in range(a.runs):
        for name, root, pin, gui in engines:
            work = out / f'{name}-{i + 1}'
            for d in ('home', 'tmp', 'cache', 'config', 'data'):
                (work / d).mkdir(parents=True)
            env = {k: v for k, v in os.environ.items()
                   if not k.startswith(('NELISP_', 'NEMACS_', 'GUI_TIMER_'))}
            env.update(HOME=str(work / 'home'), TMPDIR=str(work / 'tmp'),
                       XDG_CACHE_HOME=str(work / 'cache'), XDG_CONFIG_HOME=str(work / 'config'),
                       XDG_DATA_HOME=str(work / 'data'), LC_ALL='C.UTF-8',
                       GSETTINGS_BACKEND='memory', GUI_TIMER_OUT=str(work / 'seconds'))
            if pin:
                binary = pin / 'target/nelisp'
                env.update(NELISP_HOME=str(root), NEMACS_HOME=str(root))
                q = lambda s: json.dumps(str(s))
                form = ('(progn (nemacs-runtime-dump-reinit) '
                        f'(setq nemacs-nelisp-executable {q(binary)} '
                        'nemacs-main-options (list :driver (quote nelisp) :frontend (quote xcb) '
                        f':home {q(root)} :frontend-directory {q(gui)} '
                        ':startup-arguments (list "-Q" "--display" (getenv "DISPLAY")) '
                        f':load (list {q(probe)}))) (nemacs-main))')
                command = [str(binary), '--cold-load-from', str(pin / 'build/nemacs-runtime.dump'), '--eval', form]
            else:
                command = [str(a.gnu.resolve()), '-Q', '-l', str(probe)]
            command = ['taskset', '-c', a.cpu, 'xvfb-run', '-a', '-e', str(work / 'xvfb.log'),
                       '-s', '-screen 0 1280x900x24 -nolisten tcp -extension GLX',
                       'timeout', '--kill-after=2', '60', *command]
            with (work / 'stdout').open('wb') as stdout, (work / 'stderr').open('wb') as stderr:
                proc = subprocess.run(command, cwd=root, env=env, stdin=subprocess.DEVNULL,
                                      stdout=stdout, stderr=stderr)
            result = work / 'seconds'
            if proc.returncode or not result.exists():
                raise SystemExit(f'{name}: exit={proc.returncode}; inspect {work}')
            seconds = float(result.read_text())
            rows.append(dict(engine=name, repeat=i + 1, seconds=seconds))
            (out / 'results.json').write_text(json.dumps(rows, indent=2) + '\n')
            print(json.dumps(rows[-1]), flush=True)
    if a.max_delay is not None and any(r['seconds'] > a.max_delay for r in rows):
        raise SystemExit(f'FAIL: delay exceeded {a.max_delay}s')


if __name__ == '__main__':
    main()
