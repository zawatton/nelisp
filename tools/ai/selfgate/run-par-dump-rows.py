#!/usr/bin/env python3
import argparse
import json
import os
from pathlib import Path
import shutil
import subprocess

from lane_par_bytecode import stage_org_macs

p = argparse.ArgumentParser()
p.add_argument('--tag')
p.add_argument('--root', required=True, type=Path)
p.add_argument('--binary', type=Path)
p.add_argument('--dump', type=Path)
p.add_argument('--tests-root', type=Path)
p.add_argument('--gnu', action='store_true')
p.add_argument('--evidence', type=Path)
p.add_argument('--list-excluded', action='store_true',
               help='print excluded row names without running tests')
a = p.parse_args()
try:
    async_completion_timeout = int(os.environ.get('SELFGATE_ASYNC_COMPLETION_TIMEOUT', '360'))
except ValueError:
    p.error('SELFGATE_ASYNC_COMPLETION_TIMEOUT must be an integer')
if not 180 <= async_completion_timeout <= 900:
    p.error('SELFGATE_ASYNC_COMPLETION_TIMEOUT must be between 180 and 900 seconds')
root = a.root.resolve()
tests_root = (a.tests_root or root).resolve()
files = sorted((tests_root / 'test').glob('par-*.el'))


def excluded(test):
    return (not test.with_suffix('.gnu').exists()
            or test.stem == 'par-startup-init'
            or test.stem.endswith(('-time', '-cov', '-cost')))


if a.list_excluded:
    for test in files:
        if excluded(test):
            print(test.stem)
    raise SystemExit(0)
if any(arg is None for arg in (a.tag, a.binary, a.evidence)):
    p.error('--tag, --binary and --evidence are required to run tests')
binary = a.binary.resolve()
dump = a.dump.resolve() if a.dump else None
outdir = a.evidence.resolve() / a.tag
if outdir.exists():
    shutil.rmtree(outdir)
outdir.mkdir(parents=True)
results = {}
for test in files:
    if excluded(test):
        continue
    fixture = test.with_suffix('.gnu')
    name = test.stem
    rowhome = outdir / 'home' / name
    rowtmp = outdir / 'tmp' / name
    cwd = outdir / 'cwd' / name
    for d in (rowhome / '.emacs.d', rowtmp, cwd, rowhome / '.cache', rowhome / '.config', rowhome / '.local' / 'share'):
        d.mkdir(parents=True, exist_ok=True)
    env = dict(os.environ)
    env.update(LC_ALL='C.UTF-8', TZ='UTC', HOME=str(rowhome), TMPDIR=str(rowtmp),
               XDG_CACHE_HOME=str(rowhome / '.cache'), XDG_CONFIG_HOME=str(rowhome / '.config'),
               XDG_DATA_HOME=str(rowhome / '.local' / 'share'), NELISP_HOME=str(root),
               NELISP_GNU_LISP=str(root / 'vendor' / 'emacs-lisp'))
    if name == 'par-elc-load':
        compiler = (str(binary) if a.gnu else os.environ.get('SELFGATE_EMACS')
                    or shutil.which('emacs-31.1') or shutil.which('emacs'))
        if not compiler:
            raise SystemExit('GNU Emacs required to prepare the bytecode load fixture')
        env['NELISP_GNU_LISP'] = str(stage_org_macs(
            root, outdir / 'elc-load-lisp', compiler))
    timeout_seconds = 180
    if name == 'par-native-comp-async-responsive':
        env['PAR_ASYNC_COMPLETION_TIMEOUT'] = str(async_completion_timeout)
        # The test owns its completion deadline. Leave time for startup and
        # cleanup so the outer runner cannot kill it before it reports.
        timeout_seconds = async_completion_timeout + 30
    form = f'(progn (load {json.dumps(str(test.resolve()))} nil t t t) (terpri) (princ "NEMLSPAR-END\\n") (kill-emacs 0))'
    if a.gnu:
        cmd = [str(binary), '--batch', '-Q', '--eval', form]
    else:
        if dump is None:
            raise SystemExit('dump required for NeLisp')
        form = f'(progn (nemacs-runtime-dump-reinit) (load {json.dumps(str(test.resolve()))} nil t t t) (terpri) (princ "NEMLSPAR-END\\n") (kill-emacs 0))'
        cmd = [str(binary), '--cold-load-from', str(dump), '--eval', form]
    stdout_path = outdir / (name + '.out')
    stderr_path = outdir / (name + '.err')
    with stdout_path.open('wb') as stdout, stderr_path.open('wb') as stderr:
        proc = subprocess.run(['timeout', '--kill-after=5', f'{timeout_seconds}s', 'taskset', '-c', os.environ.get('SELFGATE_CPUS', '0-3'), *cmd],
                              cwd=cwd, env=env, stdin=subprocess.DEVNULL,
                              stdout=stdout, stderr=stderr)
    out_lines = stdout_path.read_bytes().splitlines()
    gold_lines = fixture.read_bytes().splitlines()
    if any(l.startswith(b'(') for l in gold_lines):
        actual = [line for line in out_lines if line.startswith(b'(')]
        expected = [line for line in gold_lines if line.startswith(b'(')]
    else:
        # Same rule as gate-status.sh (2026-11-30): a golden with no "(" lines
        # compares the whole output, so such a row cannot pass on any output.
        body = out_lines[:out_lines.index(b'NEMLSPAR-END')] if b'NEMLSPAR-END' in out_lines else out_lines
        while body and body[-1] == b'':
            body = body[:-1]
        actual = body
        expected = list(gold_lines)
        while expected and expected[-1] == b'':
            expected = expected[:-1]
    completed = b'NEMLSPAR-END' in stdout_path.read_bytes().splitlines()
    results[name] = {'exit': proc.returncode, 'completed': completed, 'timeout_seconds': timeout_seconds,
                     'matches_gnu': actual == expected,
                     'actual_rows': len(actual), 'expected_rows': len(expected),
                     'actual': [x.decode('utf-8', 'replace') for x in actual],
                     'expected': [x.decode('utf-8', 'replace') for x in expected]}
    print(f'{name}: exit={proc.returncode} complete={completed} '
          f"rows={len(actual)}/{len(expected)} match={actual == expected}", flush=True)
(outdir / 'summary.json').write_text(json.dumps(results, ensure_ascii=False, indent=2) + '\n')
print(f'ROWS={len(results)} MATCH={sum(x["matches_gnu"] and x["exit"] == 0 and x["completed"] for x in results.values())}')
