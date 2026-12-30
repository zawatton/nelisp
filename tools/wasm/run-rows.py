#!/usr/bin/env python3
"""Compare test/NAME.el in the wasm runtime with test/NAME.gnu.

usage: run-rows.py MODULE.wasm [test/NAME.el...] [--dump IMAGE] [--jobs N] [--table FILE]
                   [--expect FILE]

With --expect the tests are those FILE lists (a table written by --table), and
the exit status is 1 unless each one still has the listed result and number of
matching rows.

With --dump the tests run like tools/ai/selfgate/run-par-dump-rows.py runs
them in the native binary: on the editor runtime image.
"""
import argparse
import concurrent.futures
import json
import os
from pathlib import Path
import subprocess
import time

p = argparse.ArgumentParser()
p.add_argument('module', type=Path)
p.add_argument('tests', nargs='*', type=Path)
p.add_argument('--expect', type=Path, help='run the tests of this table and compare')
p.add_argument('--dump', type=Path, help='cold image written by this module')
p.add_argument('--jobs', type=int, default=4)
p.add_argument('--timeout', type=int, default=180)
p.add_argument('--table', type=Path, help='write one TSV line per test')
p.add_argument('--out', type=Path, help='keep the output of each test here')
a = p.parse_args()
root = Path(__file__).resolve().parents[2]
host = root / 'tools' / 'wasm' / 'nelisp-node.mjs'
module = a.module.resolve()
expect = {}
if a.expect:
    for line in a.expect.read_text().splitlines():
        name, result, rows = line.split('\t')[:3]
        expect[name] = (result, rows)
    a.tests = a.tests or [root / 'test' / (name + '.el') for name in expect]
if not a.tests:
    p.error('no tests')


def run(test):
    test = test.resolve()
    body = (f'(load {json.dumps(str(test))} nil t t t) (terpri) '
            '(princ "NEMLSPAR-END\\n") (kill-emacs 0))')
    if a.dump:
        args = ['--cold-load-from', str(a.dump.resolve()), '--eval', '(progn (nemacs-runtime-dump-reinit) ' + body]
    else:
        args = ['--eval', '(progn ' + body]
    env = dict(os.environ, LC_ALL='C.UTF-8', TZ='UTC', HOME='/nonexistent', NELISP_HOME=str(root),
               NELISP_GNU_LISP=str(root / 'vendor' / 'emacs-lisp'))
    started = time.monotonic()
    try:
        proc = subprocess.run(['node', '--disable-wasm-trap-handler', str(host), str(module), *args], env=env, cwd=root,
                              stdin=subprocess.DEVNULL, capture_output=True, timeout=a.timeout)
        status, out, err = proc.returncode, proc.stdout, proc.stderr
    except subprocess.TimeoutExpired as e:
        status, out, err = 'timeout', e.stdout or b'', e.stderr or b''
    lines = out.split(b'\n')
    done = b'NEMLSPAR-END' in lines
    actual = lines[:lines.index(b'NEMLSPAR-END')] if done else lines
    expected = test.with_suffix('.gnu').read_bytes().split(b'\n')
    for x in (actual, expected):
        while x and not x[-1]:
            x.pop()
    same = sum(1 for x, y in zip(actual, expected) if x == y)
    ok = done and status == 0 and actual == expected
    cause = ''
    if not ok:
        for x, y in zip(actual + [b'<end>'], expected + [b'<end>']):
            if x != y:
                cause = 'got ' + x.decode('utf-8', 'replace')[:160] + ' | want ' + y.decode('utf-8', 'replace')[:80]
                break
        if not done and err.strip():
            cause = err.decode('utf-8', 'replace').strip().split('\n')[0][:200]
    if a.out:
        a.out.mkdir(parents=True, exist_ok=True)
        (a.out / (test.stem + '.out')).write_bytes(out)
        (a.out / (test.stem + '.err')).write_bytes(err)
    return test.stem, ok, status, same, len(expected), time.monotonic() - started, cause.replace('\t', ' ')


with concurrent.futures.ThreadPoolExecutor(a.jobs) as pool:
    results = []
    for r in pool.map(run, a.tests):
        results.append(r)
        name, ok, status, same, total, seconds, cause = r
        print(f'{name}: {"ok" if ok else "FAIL"} status={status} rows={same}/{total} {seconds:.1f}s {cause}', flush=True)
print(f'TESTS={len(results)} MATCH={sum(r[1] for r in results)} '
      f'ROWS={sum(r[3] for r in results)}/{sum(r[4] for r in results)}')
if a.table:
    a.table.write_text(''.join(f'{r[0]}\t{"ok" if r[1] else "fail"}\t{r[3]}/{r[4]}\t{r[6]}\n' for r in results))
if a.expect:
    changed = 0
    for name, ok, _, same, total, _, cause in results:
        got = ('ok' if ok else 'fail', f'{same}/{total}')
        if expect.get(name) != got:
            changed += 1
            want = ' '.join(expect.get(name, ('not listed',)))
            print(f'CHANGED {name}: {" ".join(got)}, expected {want} {cause}')
    print(f'GATE-COUNT checked={len(results)} findings={changed}')
    raise SystemExit(1 if changed else 0)
