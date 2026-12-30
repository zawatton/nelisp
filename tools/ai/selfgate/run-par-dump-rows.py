#!/usr/bin/env python3
import argparse
import json
import concurrent.futures
import hashlib
import time
import os
from pathlib import Path
import shutil
import subprocess

p = argparse.ArgumentParser()
p.add_argument('--tag')
p.add_argument('--root', required=True, type=Path)
p.add_argument('--binary', type=Path)
p.add_argument('--dump', type=Path)
p.add_argument('--tests-root', type=Path)
p.add_argument('--gnu', action='store_true')
p.add_argument('--row', action='append', default=[],
               help='run one named row; repeat to select several (default: all)')
p.add_argument('--evidence', type=Path)
p.add_argument('--pattern', default='par-*.el', help='select a focused row glob; default runs every par row')
p.add_argument('--load-source', action='append', default=[], type=Path,
               help='load a source file after dump reinit (development only; repeatable)')
p.add_argument('--list-excluded', action='store_true',
               help='print excluded row names without running tests')
a = p.parse_args()
root = a.root.resolve()
tests_root = (a.tests_root or root).resolve()
files = sorted((tests_root / 'test').glob(a.pattern))
if not files:
    p.error('row pattern selected zero files')


def excluded(test):
    return (not test.with_suffix('.gnu').exists()
            or test.stem == 'par-startup-init'
            or test.stem.endswith(('-time', '-cov', '-cost')))


if a.list_excluded:
    for test in files:
        if excluded(test):
            print(test.stem)
    raise SystemExit(0)
if a.row:
    selected = set(a.row)
    eligible = {test.stem for test in files if not excluded(test)}
    unknown = selected - eligible
    if unknown:
        p.error('unknown or excluded row(s): ' + ', '.join(sorted(unknown)))
    files = [test for test in files if test.stem in selected]
if any(arg is None for arg in (a.tag, a.binary, a.evidence)):
    p.error('--tag, --binary and --evidence are required to run tests')
binary = a.binary.resolve()
dump = a.dump.resolve() if a.dump else None
outdir = a.evidence.resolve() / a.tag
if outdir.exists():
    shutil.rmtree(outdir)
outdir.mkdir(parents=True)
results = {}
with binary.open('rb') as stream:
    binary_sha256 = hashlib.file_digest(stream, 'sha256').hexdigest()
if dump:
    with dump.open('rb') as stream:
        dump_sha256 = hashlib.file_digest(stream, 'sha256').hexdigest()
else:
    dump_sha256 = None
cpus = os.environ.get('SELFGATE_CPUS', '0-3')
width = sum(int(x.split('-')[-1]) - int(x.split('-')[0]) + 1 for x in cpus.split(','))


def run_row(test):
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
    form = f'(progn (load {json.dumps(str(test.resolve()))} nil t t t) (terpri) (princ "NEMLSPAR-END\\n") (kill-emacs 0))'
    if a.gnu:
        cmd = [str(binary), '--batch', '-Q', '--eval', form]
    else:
        if dump is None:
            raise SystemExit('dump required for NeLisp')
        reloads = ' '.join(f'(load {json.dumps(str(src.resolve()))} nil t t)' for src in a.load_source)
        form = f'(progn (nemacs-runtime-dump-reinit) {reloads} (load {json.dumps(str(test.resolve()))} nil t t t) (terpri) (princ "NEMLSPAR-END\\n") (kill-emacs 0))'
        cmd = [str(binary), '--cold-load-from', str(dump), '--eval', form]
    source_sha256 = hashlib.sha256(test.read_bytes()).hexdigest()
    golden_bytes = fixture.read_bytes()
    stdout_path = outdir / (name + '.out')
    stderr_path = outdir / (name + '.err')
    # This row allows 180 seconds for its jobs, after setup and timer checks.
    # The outer watchdog must also allow that setup and cleanup; the row's
    # own 50 ms responsiveness and 180 s completion assertions remain strict.
    deadline = 300 if name == 'par-native-comp-async-responsive' else 180
    started = time.monotonic()
    with stdout_path.open('wb') as stdout, stderr_path.open('wb') as stderr:
        proc = subprocess.run(['timeout', '--kill-after=5', f'{deadline}s', 'taskset', '-c', cpus, *cmd],
                              cwd=cwd, env=env, stdin=subprocess.DEVNULL,
                              stdout=stdout, stderr=stderr)
    elapsed = time.monotonic() - started
    out_lines = stdout_path.read_bytes().splitlines()
    source_unchanged = hashlib.sha256(test.read_bytes()).hexdigest() == source_sha256
    gold_lines = golden_bytes.splitlines()
    # Every line counts (2026-12-21).  Before, a golden with any "(" line hid
    # differences in its other lines (par-replacement-literal-properties).
    body = out_lines[:out_lines.index(b'NEMLSPAR-END')] if b'NEMLSPAR-END' in out_lines else out_lines
    actual = list(body)
    expected = list(gold_lines)
    for lines in (actual, expected):
        while lines and lines[-1] == b'':
            lines.pop()
    completed = b'NEMLSPAR-END' in stdout_path.read_bytes().splitlines()
    results[name] = {'exit': proc.returncode, 'completed': completed,
                     'matches_gnu': actual == expected and source_unchanged,
                     'elapsed_seconds': elapsed, 'timeout_seconds': deadline, 'source_sha256': source_sha256,
                     'golden_sha256': hashlib.sha256(golden_bytes).hexdigest(),
                     'binary_sha256': binary_sha256, 'dump_sha256': dump_sha256,
                     'source_unchanged': source_unchanged,
                     'actual_rows': len(actual), 'expected_rows': len(expected),
                     'actual': [x.decode('utf-8', 'replace') for x in actual],
                     'expected': [x.decode('utf-8', 'replace') for x in expected]}
    print(f'{name}: exit={proc.returncode} complete={completed} '
          f"rows={len(actual)}/{len(expected)} match={actual == expected and source_unchanged} elapsed={elapsed:.2f}s", flush=True)


# Rows run beside each other, one per CPU of SELFGATE_CPUS (2026-12-30: 30 minutes became about 5).  Each has its own
# HOME, TMPDIR and directory.  Rows which do not pass are run once more, alone and in fresh directories, because some
# measure time; that run counts and its entry says 'rerun_alone'.
selected_files = [test for test in files if not excluded(test)]
with concurrent.futures.ThreadPoolExecutor(width) as pool:
    for job in [pool.submit(run_row, test) for test in selected_files]:
        job.result()
if width > 1:
    for test in selected_files:
        r = results[test.stem]
        if not (r['matches_gnu'] and r['exit'] == 0 and r['completed']):
            for sub in ('home', 'tmp', 'cwd'):
                shutil.rmtree(outdir / sub / test.stem, ignore_errors=True)
            run_row(test)
            results[test.stem]['rerun_alone'] = True
results = dict(sorted(results.items()))
if not results:
    p.error('row pattern selected zero runnable rows')
(outdir / 'summary.json').write_text(json.dumps(results, ensure_ascii=False, indent=2) + '\n')
print(f'ROWS={len(results)} MATCH={sum(x["matches_gnu"] and x["exit"] == 0 and x["completed"] for x in results.values())}')
