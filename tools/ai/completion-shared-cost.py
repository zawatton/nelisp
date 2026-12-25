#!/usr/bin/env python3
"""Isolate each fixed-string probe in a fresh process, with bounded memory.

Example: python3 tools/ai/completion-shared-cost.py --tree ../../r154ctl
         --cpu 12 --output .lane-tmp/base-cost.json
GNU: add --gnu. The C-only interval stages have no GNU Lisp entry point.
"""
import argparse
import json
import os
from pathlib import Path
import resource
import statistics
import subprocess

ROOT = Path(__file__).resolve().parents[2]


def cap():
    resource.setrlimit(resource.RLIMIT_AS, (8388608 * 1024,) * 2)


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument('--tree', type=Path, default=ROOT)
    p.add_argument('--cpu', type=int, required=True, choices=(10, 12, 13, 14))
    p.add_argument('--gnu', action='store_true')
    p.add_argument('--emacs', default='emacs-31.1')
    p.add_argument('--output', type=Path, required=True)
    p.add_argument('--only', action='append')
    p.add_argument('--groups', type=int, choices=(0, 1, 3), default=1)
    a = p.parse_args()
    tree = a.tree.resolve()
    output = a.output.resolve()
    output.parent.mkdir(parents=True, exist_ok=True)
    names = ['empty', 'search', 'data', 'reuse', 'beg', 'end', 'pop', 'copy', 'first', 'pair']
    if not a.gnu:
        names += ['checks', 'tree', 'publish', 'merge', 'mirror', 'convert']
    if a.only:
        unknown = set(a.only) - set(names)
        if unknown:
            p.error(f'unknown probes: {sorted(unknown)}')
        names = a.only
    results = {}
    for name in names:
        env = dict(os.environ, COMPL_COST_ONLY=name, COMPL_COST_GROUPS=str(a.groups), NELISP_HOME=str(tree),
                   TMPDIR=str(output.parent))
        source = ROOT / 'tools/ai/completion-shared-cost.el'
        if a.gnu:
            command = [a.emacs, '--batch', '-Q', '--load', str(source)]
        else:
            expression = ('(progn (nemacs-runtime-dump-reinit) (load '
                          + json.dumps(str(source)) + ' nil t t))')
            command = [str(tree / 'target/nelisp'), '--cold-load-from',
                       str(tree / 'build/nemacs-runtime.dump'), '--eval', expression]
        stem = output.parent / (output.stem + '-' + name)
        with stem.with_suffix('.out').open('wb') as out, stem.with_suffix('.err').open('wb') as err:
            proc = subprocess.run(['taskset', '-c', str(a.cpu), *command],
                                  stdout=out, stderr=err, env=env, cwd=tree,
                                  timeout=120, preexec_fn=cap)
        if proc.returncode or stem.with_suffix('.err').stat().st_size:
            raise RuntimeError(f'{name}: exit {proc.returncode}; see {stem}.err')
        lines = stem.with_suffix('.out').read_text().splitlines()
        line = next(x for x in lines if x.startswith('MICRO ' + name + ' '))
        values = [float(x) for x in line.split(' ', 2)[2].strip('()').split()]
        results[name] = dict(samples_ns=values, median_ns=statistics.median(values))
    output.write_text(json.dumps(results, indent=2) + '\n')
    print(json.dumps({name: round(row['median_ns'], 1) for name, row in results.items()}))


if __name__ == '__main__':
    main()
