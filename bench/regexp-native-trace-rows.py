#!/usr/bin/env python3
"""Run each regexp parity workload in an isolated, instrumented runtime.

No owner configuration; this measures routes, not uninstrumented speed.
Use --root TREE --out TREE/.lane-tmp/traces; existing outputs are refused.
"""
import argparse
import json
import os
from pathlib import Path
import resource
import subprocess

p = argparse.ArgumentParser()
p.add_argument('--root', type=Path, required=True)
p.add_argument('--out', type=Path, required=True)
p.add_argument('--cpu', type=int, default=22)
p.add_argument('--binary', type=Path)
p.add_argument('--dump', type=Path)
p.add_argument('--resume', action='store_true')
a = p.parse_args()
root = a.root.resolve()
out = a.out.resolve()
out.mkdir(parents=True, exist_ok=a.resume)
os.sched_setaffinity(0, {a.cpu})
resource.setrlimit(resource.RLIMIT_AS, (8 * 1024**3, 8 * 1024**3))
env = dict(os.environ, NELISP_HOME=str(root), RX_ROOT=str(root), RX_ONLY_SETUP='1',
           HOME=str(out / 'home'), TMPDIR=str(out / 'tmp'))
for directory in ('home', 'tmp'):
    (out / directory).mkdir(exist_ok=a.resume)
files = sorted({*root.glob('test/par-*regexp*.el'), *root.glob('test/par-rx-*.el')})
results = json.loads((out / 'results.json').read_text()) if a.resume and (out / 'results.json').exists() else []
finished = {r['row'] for r in results}
for row in files:
    if row.stem in finished:
        continue
    cached = out / (row.stem + '.out')
    if a.resume and cached.exists() and b'RXNC-END' in cached.read_bytes():
        data = cached.read_bytes()
        results.append(dict(row=row.stem, code='completed-before-recovery', complete=True, row_error=b'TRACE-ROW-ERROR' in data))
        (out / 'results.json').write_text(json.dumps(results, indent=2) + '\n')
        continue
    form = ('(progn (nemacs-runtime-dump-reinit) '
            f'(setq default-directory {json.dumps(str(root) + "/")}) '
            f'(load {json.dumps(str(root / "bench/regexp-native-census.el"))} nil t t) '
            f'(setq rxnc-phase (quote {row.stem})) '
            f'(condition-case err (load {json.dumps(str(row))} nil t t) '
            '(error (princ (format "TRACE-ROW-ERROR %S\\n" err)))) '
            '(princ "RXNC-TABLE\\n") '
            '(maphash (lambda (k v) (prin1 (list k (aref v 0) (aref v 1))) (terpri)) rxnc-rows) '
            '(princ "RXNC-DECLINES\\n") '
            '(maphash (lambda (k v) (prin1 (list k (aref v 0) (aref v 1))) (terpri)) rxnc-declines) '
            '(princ "RXNC-END\\n"))')
    with (out / (row.stem + '.out')).open('w') as stdout, (out / (row.stem + '.err')).open('w') as stderr:
        try:
            run = subprocess.run([str((a.binary or root / 'target/nelisp').resolve()), '--cold-load-from',
                                  str((a.dump or root / 'build/nemacs-runtime.dump').resolve()), '--eval', form],
                                 cwd=root, env=env, stdout=stdout, stderr=stderr, timeout=60)
            code = run.returncode
        except subprocess.TimeoutExpired:
            code = 'timeout'
    output = (out / (row.stem + '.out')).read_bytes()
    complete = b'RXNC-END' in output
    results.append(dict(row=row.stem, code=code, complete=complete,
                        row_error=b'TRACE-ROW-ERROR' in output))
    (out / 'results.json').write_text(json.dumps(results, indent=2) + '\n')
print(json.dumps(dict(rows=len(results), completed=sum(r['complete'] for r in results))))
