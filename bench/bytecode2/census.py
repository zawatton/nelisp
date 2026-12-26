#!/usr/bin/env python3
"""Instructions per operation of the rows in ops.el, GNU Emacs against NeLisp.

  census.py --binary BIN --dump DUMP --json OUT [--gnu-json CACHE] [--rows a,b]

Both programs load the same ops.elc, compiled by GNU.  A row's cost is
(Ir(N2) - Ir(N1)) / (N2 - N1) under callgrind, minus the empty loop.  --symbols
ROW prints the functions the difference is spent in (NeLisp only).
"""
import argparse, collections, json, os, re, subprocess, tempfile
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path
HERE = Path(__file__).resolve().parent
ROOT = HERE.parent.parent
p = argparse.ArgumentParser()
p.add_argument('--binary', type=Path); p.add_argument('--dump', type=Path)
p.add_argument('--gnu', default='emacs'); p.add_argument('--json', type=Path)
p.add_argument('--gnu-json', type=Path); p.add_argument('--before', type=Path)
p.add_argument('--rows', default=''); p.add_argument('--symbols', default='')
p.add_argument('--top', type=int, default=25)
p.add_argument('-n', type=int, default=2000); p.add_argument('-j', type=int, default=4)
a = p.parse_args()
tmp = Path(tempfile.mkdtemp(prefix='b2-'))
env = dict(os.environ, LC_ALL='C.UTF-8', HOME=str(tmp), NELISP_HOME=str(ROOT),
           NELISP_GNU_LISP=str(ROOT / 'vendor' / 'emacs-lisp'))
(tmp / 'ops.el').write_bytes((HERE / 'ops.el').read_bytes())
subprocess.run([a.gnu, '-Q', '--batch', '-f', 'batch-byte-compile', str(tmp / 'ops.el')],
               check=True, capture_output=True, env=env)
names = re.findall(r'^\(b2-op ([^ ()]+)', (HERE / 'ops.el').read_text(), re.M)

startup = {}

def marker(side):
    if side == 'gnu': return 'Femacs_pid'
    nm = subprocess.run(['nm', str(a.binary)], capture_output=True, text=True).stdout
    # valgrind reports the functions of this static image by address.
    return '0x' + re.search(r'^([0-9a-f]+) T nl_os_close_handle$', nm, re.M).group(1)

def chunk(side, k, rows):
    """Run ROWS in one process; the marker function dumps the counters."""
    body = f'(load "{tmp}/ops.elc" nil t t) (b2-run (quote ({" ".join(rows)})) {a.n}) (kill-emacs 0)'
    if side == 'gnu':
        cmd = [a.gnu, '-Q', '--batch', '--eval', f'(progn {body})']
    else:
        cmd = [str(a.binary), '--cold-load-from', str(a.dump), '--eval',
               f'(progn (nemacs-runtime-dump-reinit) {body})']
    out = tmp / f'{side}-{k}.cg'
    r = subprocess.run(['setarch', '-R', 'valgrind', '--tool=callgrind', f'--callgrind-out-file={out}',
                        f'--dump-before={marker(side)}'] + cmd, capture_output=True, text=True, env=env, cwd=tmp)
    done = re.findall(r'^ROW (\S+)', r.stdout, re.M)
    for l in re.findall(r'^BAD.*', r.stdout, re.M): print(side, l)
    dumps = sorted(tmp.glob(f'{side}-{k}.cg.*'), key=lambda q: int(q.suffix[1:]))
    # The markers before the first row (startup) come first; a finished run has
    # three for each row.
    # Another call of the marker function in between would shift every row.
    before = len(dumps) - 3 * len(rows)
    dumps = dumps[-3 * len(rows):]
    if side in startup and before > startup[side] and not r.returncode:
        if len(rows) == 1: return chunk(side, k + 'r', rows)
        h = len(rows) // 2
        return {**chunk(side, k + 'a', rows[:h]), **chunk(side, k + 'b', rows[h:])}
    if r.returncode or len(done) != len(rows) or len(dumps) != 3 * len(rows):
        if not dumps:
            raise SystemExit(f'{side}: the marker function never ran; {r.stdout[-300:]} {r.stderr[-300:]}')
        if len(rows) == 1:
            print(f'{side} {rows[0]} FAILED exit={r.returncode} {r.stderr[-300:]}'); return {rows[0]: None}
        h = len(rows) // 2
        return {**chunk(side, k + 'a', rows[:h]), **chunk(side, k + 'b', rows[h:])}
    return {row: (dumps[3 * i + 1], dumps[3 * i + 2]) for i, row in enumerate(rows)}

def ir(f):
    return int(re.search(r'^(?:totals|summary): (\d+)', f.read_text(), re.M).group(1))

def chunks(side, rows):
    if side not in startup:   # the marker calls of a start-up, from two short runs
        def count(i):
            chunk(side, f's{i}', ['loop'])
            return len(list(tmp.glob(f'{side}-s{i}.cg.*'))) - 3
        with ThreadPoolExecutor(2) as ex: startup[side] = min(ex.map(count, range(2)))
    parts = [rows[i::a.j] for i in range(a.j) if rows[i::a.j]]
    with ThreadPoolExecutor(a.j) as ex:
        got = {}
        for d in ex.map(lambda t: chunk(side, str(t[0]), t[1]), enumerate(parts)): got.update(d)
    return got

def table(side, rows):
    return {r: v and (ir(v[1]) - ir(v[0])) / a.n for r, v in chunks(side, rows).items()}

def symbols(rows):
    nm = subprocess.run(['nm', '-n', str(a.binary)], capture_output=True, text=True).stdout
    names = {int(x[0], 16): x[2] for x in map(str.split, nm.splitlines()) if len(x) == 3 and x[1] in 'Tt'}
    for row, v in chunks('nelisp', rows).items():
        if v is None: continue
        tot = []; ids = {}
        # Names are given once per process, in the first dump that has them.
        for f in v:
            c = collections.Counter(); calls = collections.Counter(); cur = callee = None; skip = False
            for line in f.read_text().splitlines():
                m = re.match(r'(c?fn)=\((\d+)\)(?: (.*))?', line)
                if m:
                    if m.group(3): ids[m.group(2)] = m.group(3)
                    if m.group(1) == 'fn': cur = ids.get(m.group(2), m.group(2))
                    else: callee = ids.get(m.group(2), m.group(2))
                elif line.startswith('calls='):
                    skip = True; calls[callee] += int(line[6:].split()[0])
                elif re.match(r'[+\-*0-9]', line):
                    if skip: skip = False
                    else: c[cur] += int(line.split()[1])
            tot.append((c, calls))
        print(f'== {row}')
        d = {k: (tot[1][0][k] - tot[0][0][k]) / a.n for k in tot[1][0]}
        for k, v2 in sorted(d.items(), key=lambda x: -x[1])[:a.top]:
            if v2 > 0.5:
                m = re.match(r'0x([0-9a-f]+)', k or '')
                print(f'{v2:10.1f} x{(tot[1][1][k] - tot[0][1][k]) / a.n:<6.1f} {names.get(int(m.group(1), 16), k) if m else k}')

if a.symbols:
    symbols(a.symbols.split(','))
    raise SystemExit
rows = a.rows.split(',') if a.rows else names
if 'loop' not in rows: rows = ['loop'] + rows
gnu = json.loads(a.gnu_json.read_text()) if a.gnu_json and a.gnu_json.exists() else {}
miss = [r for r in rows if r not in gnu]
if miss: gnu.update(table('gnu', miss))
if a.gnu_json: a.gnu_json.write_text(json.dumps(gnu, indent=0))
us = table('nelisp', rows)
if a.json: a.json.write_text(json.dumps(us, indent=0))
old = json.loads(a.before.read_text()) if a.before else {}
def net(t, r):
    return None if t.get(r) is None or t.get('loop') is None else t[r] - (t['loop'] if r != 'loop' else 0)
res = []
for r in rows:
    g, u, b = net(gnu, r), net(us, r), net(old, r)
    res.append((u / max(g, 1) if g is not None and u is not None else 9999, r, g, u, b))
f = lambda v: 'FAIL' if v is None else f'{v:.0f}'
print('| operation | GNU |' + (' before |' if old else '') + ' NeLisp | ratio |')
print('|---|---|' + ('---|' if old else '') + '---|---|')
for q, r, g, u, b in sorted(res, reverse=True):
    print(f'| {r} | {f(g)} |' + (f' {f(b)} |' if old else '') + f' {f(u)} | {q:.2f} |')
