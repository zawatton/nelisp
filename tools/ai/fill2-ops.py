#!/usr/bin/env python3
"""Instructions per operation of the filling path, on GNU and on the runtime.

fill2-ops.py [--binary B --dump D] [--gnu EMACS] [--ops a,b] [--load X.el] > TABLE
fill2-ops.el runs every operation between two calls of a function Callgrind
dumps its counts at, so one process per side measures all of them.  A cost is
the count between the marks less the empty loop's, by the repetitions.  Both
sides must print the same buffer, or the row says MISMATCH.  --out keeps the
profiles, OP.WHO.cg.
"""
import argparse
import concurrent.futures as cf
import os
import re
import shutil
import subprocess
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SRC = ROOT / 'tools/ai/fill2-ops.el'
p = argparse.ArgumentParser()
p.add_argument('--binary', default=ROOT / 'target/nelisp', type=Path)
p.add_argument('--dump', default=ROOT / 'build/nemacs-runtime.dump', type=Path)
p.add_argument('--gnu', default='emacs')
p.add_argument('--ops', default='')
p.add_argument('--out', type=Path)
p.add_argument('--load', action='append', default=[], help='extra Lisp for the runtime')
a = p.parse_args()
out = (a.out or Path(tempfile.mkdtemp(prefix='fill2-ops-'))).resolve()
out.mkdir(parents=True, exist_ok=True)


def measure(who):
    d = out / f'.{who}'
    shutil.rmtree(d, ignore_errors=True)
    d.mkdir()
    env = dict(os.environ, FILL2_OPS=a.ops, LC_ALL='C.UTF-8', TZ='UTC',
               NELISP_HOME=str(ROOT), NELISP_GNU_LISP=str(ROOT / 'vendor/emacs-lisp'))
    if who == 'gnu':
        mark = 'Ffloat_time'
        cmd = [a.gnu, '--batch', '-Q', '-l', str(SRC)]
    else:
        nm = subprocess.run(['nm', str(a.binary)], capture_output=True, text=True, check=True).stdout
        mark = '0x' + re.search(r'^([0-9a-f]+) . wf_ft_convert_w$', nm, re.M)[1]
        loads = ' '.join(f'(load "{Path(x).resolve()}" nil t t)' for x in a.load)
        cmd = [str(a.binary.resolve()), '--cold-load-from', str(a.dump.resolve()), '--eval',
               f'(progn (nemacs-runtime-dump-reinit) {loads} (load "{SRC}" nil t t) (kill-emacs 0))']
    r = subprocess.run(['valgrind', '--tool=callgrind', f'--callgrind-out-file={d}/cg',
                        f'--dump-before={mark}', *cmd], env=env, cwd=out, capture_output=True,
                       text=True, errors='replace', stdin=subprocess.DEVNULL)
    rows = [x.split(' ', 3)[1:] for x in r.stdout.splitlines() if x.startswith('FILL2 ')]
    # Dump 1 ends at the first mark; row i lies between marks 2i+2 and 2i+3.
    # Only the dumps after the first operation's own begin are its costs.
    dumps = sorted(d.glob('cg.*'), key=lambda f: int(f.name.split('.')[1]))
    if len(dumps) < 2 * len(rows) + 1 or not rows:
        raise SystemExit(f'{who}: {len(dumps)} dumps for {len(rows)} rows\n{r.stderr[-1500:]}')
    got = {}
    for i, (op, n, state) in enumerate(rows):
        f = dumps[2 * i + 2]
        total = int(re.search(r'^(?:summary|totals): (\d+)', f.read_text(errors='replace'), re.M)[1])
        f.replace(out / f'{op}.{who}.cg')
        got[op] = (total, int(n), state)
    shutil.rmtree(d)
    return got


with cf.ThreadPoolExecutor(2) as ex:
    gnu, nl = ex.map(measure, ('gnu', 'nl'))


def cost(side, op):
    total, n, _ = side[op]
    return total / n - side['empty'][0] / side['empty'][1]


print('operation\tgnu\truntime\tratio\tnote')
for op in gnu:
    if op not in nl:
        print(f'{op}\t{cost(gnu, op):.0f}\t-\t-\tFAILED')
        continue
    g, n = cost(gnu, op), cost(nl, op)
    ratio = f'{n / g:.2f}' if g > 0.5 else '-'
    note = '' if gnu[op][1:] == nl[op][1:] else 'MISMATCH'
    print(f'{op}\t{g:.0f}\t{n:.0f}\t{ratio}\t{note}')
