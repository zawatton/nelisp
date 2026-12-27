#!/usr/bin/env python3
"""Instructions per text-property call, in GNU Emacs and in the built runtime.

  python3 tools/ai/textprop-cost.py [--json OUT] [--only REGEX] [-n 200]

Every cell runs twice under callgrind: with the operation and with an empty
loop.  The difference divided by N is the cost.  Counts are local evidence
only.  --table prints the markdown table of a saved --json file.
"""
import argparse, concurrent.futures, json, os, re, subprocess, sys, tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CASES = ROOT / 'tools/ai/textprop-cost.el'
OPS = ['put', 'put-same', 'add', 'set', 'remove', 'remove-list', 'face', 'alter', 'fontlock',
       'propertize', 'insert']
SIZES = [0, 10, 1000, 20000]


def cells():
    out = []
    for op in OPS:
        if op == 'propertize':
            out.append((op, 'str', 0, 'plain'))
            continue
        for obj in ('buf', 'str'):
            if op == 'insert' and obj == 'str':
                continue
            out += [(op, obj, n, 'plain') for n in SIZES]
    for op in ('put', 'add', 'set', 'remove', 'fontlock', 'insert'):
        out += [(op, 'buf', 1000, v) for v in ('undo', 'hooks', 'markers')]
    return out


def measure(engine, args, cell, which):
    op, obj, n, variant = cell
    body = f"'{op}" if which else 'nil'
    form = (f'(progn (load "{CASES}" nil t) (tpc-setup \'{op} \'{obj} {n} \'{variant})'
            f' (tpc-run {body} 40) (tpc-run {body} {args.n}) (princ "TPC-END\\n") (kill-emacs 0))')
    with tempfile.TemporaryDirectory(prefix='textprop-cost.') as tmp:
        env = dict(os.environ, LC_ALL='C.UTF-8', TZ='UTC', HOME=tmp, NELISP_HOME=str(ROOT))
        out = Path(tmp) / 'cg'
        if engine == 'gnu':
            command = ['emacs', '--batch', '-Q', '--eval', form]
        else:
            command = [args.binary, '--cold-load-from', args.dump, '--eval',
                       '(progn (nemacs-runtime-dump-reinit) ' + form[len('(progn '):]]
        done = subprocess.run(['valgrind', '--tool=callgrind', f'--callgrind-out-file={out}', *command],
                              cwd=tmp, env=env, capture_output=True, text=True, errors='replace',
                              stdin=subprocess.DEVNULL, timeout=1800)
        if done.returncode or 'TPC-END' not in done.stdout:
            tail = [x for x in (done.stdout + done.stderr).splitlines() if not x.startswith('==')]
            return 'error: ' + ' '.join(tail[-3:])[:200]
        return int(re.search(r'^summary:\s+(\d+)', out.read_text(errors='replace'), re.M)[1])


def table(data):
    lines = ['| op | object | intervals | variant | GNU | runtime | ratio |',
             '|---|---|---:|---|---:|---:|---:|']
    for row in data:
        g, r = row['gnu'], row['runtime']
        ratio = f'{r / g:.1f}' if isinstance(g, float) and isinstance(r, float) and g > 0 else '-'
        fmt = lambda v: f'{v:.0f}' if isinstance(v, float) else 'error'
        lines.append(f"| {row['op']} | {row['object']} | {row['intervals']} | {row['variant']} "
                     f"| {fmt(g)} | {fmt(r)} | {ratio} |")
    return '\n'.join(lines)


def main():
    parser = argparse.ArgumentParser(description=__doc__,
                                     formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument('-n', type=int, default=200)
    parser.add_argument('--only', default='', help='regex over "op object intervals variant"')
    parser.add_argument('--json', type=Path)
    parser.add_argument('--table', type=Path, help='print the table of a saved --json file')
    parser.add_argument('--binary', default=None)
    parser.add_argument('--dump', default=str(ROOT / 'build/nemacs-runtime.dump'))
    parser.add_argument('--gnu-from', type=Path, help='reuse the GNU column of a saved file')
    args = parser.parse_args()
    if args.table:
        print(table(json.loads(args.table.read_text())))
        return
    if not args.binary:
        built = [p for p in (ROOT / 'target/nelisp-dynamic', ROOT / 'target/nelisp') if p.exists()]
        args.binary = str(built[0])
    args.binary = str(Path(args.binary).resolve())
    args.dump = str(Path(args.dump).resolve())
    old = {}
    if args.gnu_from:
        for row in json.loads(args.gnu_from.read_text()):
            old[(row['op'], row['object'], row['intervals'], row['variant'])] = row['gnu']
    chosen = [c for c in cells() if re.search(args.only, ' '.join(map(str, c)))]
    jobs = [(e, c, w) for c in chosen for e in ('gnu', 'runtime') for w in (True, False)
            if not (e == 'gnu' and c in old)]
    with concurrent.futures.ThreadPoolExecutor(os.cpu_count() or 2) as pool:
        results = dict(zip(jobs, pool.map(lambda j: measure(j[0], args, j[1], j[2]), jobs)))
    data = []
    for c in chosen:
        row = dict(zip(('op', 'object', 'intervals', 'variant'), c))
        for e in ('gnu', 'runtime'):
            if e == 'gnu' and c in old:
                row[e] = old[c]
                continue
            a, b = results[e, c, True], results[e, c, False]
            if isinstance(a, int) and isinstance(b, int):
                row[e] = (a - b) / args.n
            else:
                row[e] = a if isinstance(a, str) else b
        data.append(row)
    if args.json:
        args.json.write_text(json.dumps(data, indent=1))
    print(table(data))
    for row in data:
        for e in ('gnu', 'runtime'):
            if isinstance(row[e], str):
                print(f"{e} {row['op']} {row['object']} {row['intervals']}: {row[e]}", file=sys.stderr)


if __name__ == '__main__':
    main()
