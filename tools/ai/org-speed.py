#!/usr/bin/env python3
"""Five Org operations (tools/ai/org-speed.el): GNU against the runtime.

  python3 tools/ai/org-speed.py time              seconds, GNU and runtime
  python3 tools/ai/org-speed.py instructions      runtime instructions per operation (callgrind)
  python3 tools/ai/org-speed.py profile           calls, self and inclusive time per function
  python3 tools/ai/org-speed.py gnu-calls         GNU call counts for the profiled functions

--ops, -n, --binary, --dump, --out (default build/org-speed) apply to all.
`gnu-calls' reads the profiles, so run `profile' first.  Counts and times are
local evidence only.
"""
import argparse
import collections
import concurrent.futures
import csv
import importlib.util
import json
import os
from pathlib import Path
import re
import subprocess
import sys

ROOT = Path(__file__).resolve().parents[2]
OPS = ['week', 'todo', 'columns', 'export', 'clock']


def lisp(text):
    return json.dumps(str(text))


def environment(args, ops):
    return dict(os.environ, LC_ALL='C.UTF-8', TZ='UTC', ORG_SPEED_N=str(args.n),
                ORG_SPEED_OPS=' '.join(ops), NELISP_HOME=str(ROOT),
                NELISP_GNU_LISP=str(ROOT / 'vendor' / 'emacs-lisp'))


def runtime(args, form, ops, prefix=()):
    text = f'(progn (nemacs-runtime-dump-reinit) {form} (kill-emacs 0))'
    command = [*prefix, str(args.binary), '--cold-load-from', str(args.dump), '--eval', text]
    done = subprocess.run(command, cwd=ROOT, env=environment(args, ops), stdin=subprocess.DEVNULL,
                          capture_output=True, text=True, errors='replace')
    if done.returncode:
        sys.exit(f'runtime run failed ({done.returncode}):\n{done.stdout[-2000:]}{done.stderr[-2000:]}')
    return done.stdout


def load_driver():
    return f'(load {lisp(ROOT / "tools/ai/org-speed.el")} nil t t t)'


def times(output):
    return {m[1]: float(m[2]) for m in re.finditer(r'^org-speed (\w+) ([0-9.]+)$', output, re.M)}


def cmd_time(args):
    gnu = subprocess.run(['emacs', '--batch', '-Q', '-l', str(ROOT / 'tools/ai/org-speed.el'),
                          '-f', 'org-speed-main'], env=environment(args, args.ops),
                         capture_output=True, text=True, check=True).stdout
    mine = runtime(args, load_driver() + ' (org-speed-main)', args.ops)
    print(f'{"op":8} {"GNU s":>8} {"runtime s":>10} {"ratio":>6}')
    g, m = times(gnu), times(mine)
    for op in args.ops:
        print(f'{op:8} {g[op]:8.3f} {m[op]:10.3f} {m[op] / max(g[op], 0.001):6.1f}')


def native_namer(args, rows_file):
    spec = importlib.util.spec_from_file_location('native_profile', ROOT / 'tools/ai/native-profile.py')
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    rows = {int(a): b for a, b in (x.split(' ', 1) for x in rows_file.read_text().splitlines())}
    return module, module.Namer(args.binary, ROOT, rows)


def callgrind_run(args, op):
    """Instructions of one process: setup, then OP (none when OP is None)."""
    data = args.out / f'callgrind.{op or "setup"}'
    rows = args.out / 'rows'
    form = load_driver() + ' (org-speed-setup)'
    if op:
        form += f" (org-speed-run '{op})"
    else:
        form += (f' (write-region (mapconcat (lambda (row) (format "%s %s\\n" (nth 1 row) (car row)))'
                 f' (and (boundp (quote nelisp-nc--table)) nelisp-nc--table) "") nil {lisp(rows)} nil (quote silent))')
    runtime(args, form, args.ops, ['valgrind', '--tool=callgrind', '--dump-instr=yes', '--compress-pos=no',
                                   '--compress-strings=no', f'--callgrind-out-file={data}'])
    return data


def cmd_instructions(args):
    with concurrent.futures.ThreadPoolExecutor(os.cpu_count()) as pool:
        data = dict(zip([None, *args.ops], pool.map(lambda op: callgrind_run(args, op), [None, *args.ops])))
    module, namer = native_namer(args, args.out / 'rows')
    costs = {op: module.read_callgrind(path, args.binary) for op, path in data.items()}
    totals = {}
    for op in args.ops:
        per = collections.Counter()
        for sign, which in ((1, op), (-1, None)):
            for (obj, address), amount in costs[which].items():
                per[namer(obj, address, None)] += sign * amount
        totals[op] = sum(per.values())
        with (args.out / f'{op}.native').open('w') as out:
            for (kind, label), amount in per.most_common(60):
                out.write(f'{amount:14d}  {kind:8}  {label}\n')
    (args.out / 'instructions.json').write_text(json.dumps(totals))
    for op in args.ops:
        print(f'{op:8} {totals[op] / 1e6:12.1f} M instructions')


def profile_form(args, op):
    return (load_driver() + f' (load {lisp(ROOT / "lisp/nelisp-profiler.el")} nil t t t)'
            f' (setq nelisp-profiler-renderer {lisp(ROOT / "tools/dev/nelisp-profiler.py")})'
            ' (org-speed-setup) (garbage-collect) (nelisp-profiler-start)'
            f" (org-speed-run '{op}) (nelisp-profiler-stop)"
            f' (nelisp-profiler-report {lisp(args.out / (op + ".prof"))})')


def functions(args, op):
    """Rows of the profile of OP: name, calls, self ns, inclusive ns, tier, row."""
    with (args.out / f'{op}.prof.tsv').open(newline='') as stream:
        return [(r['function'], int(r['calls']), int(r['self_ns']), int(r['inclusive_ns']),
                 r['dominant_tier'], r['native_row'])
                for r in csv.DictReader(stream, delimiter='\t') if r['kind'] == 'function']


def cmd_profile(args):
    for op in args.ops:
        runtime(args, profile_form(args, op), [op])
        rows = functions(args, op)
        print(f'== {op}: top by self time')
        for name, calls, self_ns, incl, tier, _ in sorted(rows, key=lambda r: -r[2])[:args.top]:
            print(f'{self_ns / 1e6:9.1f} ms self {incl / 1e6:9.1f} ms incl {calls:9d} calls {tier:8} {name}')


GNU_COUNT = r''';;; -*- lexical-binding: t; -*-
(load %(driver)s nil t t t)
(defvar org-speed--counts (make-hash-table :test 'eq))
(org-speed-setup)
(require 'ox-ascii)
(dolist (name (split-string %(names)s))
  (let ((s (intern-soft name)))
    (when (and s (fboundp s) (functionp (symbol-function s)))
      (let ((cell s))
        (advice-add s :before (lambda (&rest _) (cl-incf (gethash cell org-speed--counts 0)))
                    '((name . org-speed-count)))))))
(org-speed-run '%(op)s)
(let ((counts (copy-hash-table org-speed--counts)))
  (maphash (lambda (s n) (princ (format "COUNT %%s %%d\n" s n))) counts))
'''

# Advising these would recurse in the counter itself.
UNSAFE = {'gethash', 'puthash', 'apply', 'funcall', '+', '1+', 'add1', 'cl-incf', 'eq', 'symbol-function',
          '[unattributed]'}


def cmd_gnu_calls(args):
    for op in args.ops:
        rows = functions(args, op)
        chosen = {r[0] for key in (1, 2, 3) for r in sorted(rows, key=lambda r: -r[key])[:args.top]} - UNSAFE
        script = args.out / f'gnu-{op}.el'
        script.write_text(GNU_COUNT % {'driver': lisp(ROOT / 'tools/ai/org-speed.el'),
                                       'names': lisp(' '.join(sorted(chosen))), 'op': op})
        done = subprocess.run(['emacs', '--batch', '-Q', '-l', str(script)], env=environment(args, [op]),
                              capture_output=True, text=True)
        counts = {m[1]: int(m[2]) for m in re.finditer(r'^COUNT (\S+) (\d+)$', done.stdout, re.M)}
        if done.returncode or not counts:
            sys.exit(f'GNU run failed: {done.stderr[-2000:]}')
        with (args.out / f'{op}.calls').open('w') as out:
            out.write('function\tself_ms\tincl_ms\truntime_calls\tgnu_calls\n')
            for name, calls, self_ns, incl, _, _ in sorted(rows, key=lambda r: -r[2]):
                if name in chosen:
                    out.write(f'{name}\t{self_ns / 1e6:.1f}\t{incl / 1e6:.1f}\t{calls}\t{counts.get(name, 0)}\n')
        print(f'wrote {args.out / (op + ".calls")}')


def main():
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument('command', choices=('time', 'instructions', 'profile', 'gnu-calls'))
    parser.add_argument('--ops', default=' '.join(OPS), type=str)
    parser.add_argument('-n', type=int, default=2000, help='headings (default 2000)')
    parser.add_argument('--top', type=int, default=40)
    parser.add_argument('--binary', type=Path)
    parser.add_argument('--dump', type=Path, default=ROOT / 'build/nemacs-runtime.dump')
    parser.add_argument('--out', type=Path, default=ROOT / 'build/org-speed')
    args = parser.parse_args()
    args.ops = args.ops.split()
    built = [p for p in (ROOT / 'target/nelisp-dynamic', ROOT / 'target/nelisp') if p.exists()]
    args.binary = (args.binary or built[0]).resolve()
    args.dump = args.dump.resolve()
    args.out = args.out.resolve()
    args.out.mkdir(parents=True, exist_ok=True)
    {'time': cmd_time, 'instructions': cmd_instructions, 'profile': cmd_profile,
     'gnu-calls': cmd_gnu_calls}[args.command](args)


if __name__ == '__main__':
    main()
