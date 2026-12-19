#!/usr/bin/env python3
"""Check matched canonical pe/sk/ucl/ld1 medians from measure-ir.sh TSVs.

Record artifact hashes alongside every comparison. Three repetitions and
identical iteration counts are mandatory; compute from raw counts, not the
runner's rounded per-call column. The acceptance limit is exactly +/-0.05%.
"""
import argparse
import csv
from fractions import Fraction
import hashlib
import json
from pathlib import Path
import statistics

ROWS = {'pe', 'sk', 'ucl', 'ld1'}


def read(path):
    out = {row: {} for row in ROWS}
    for fields in csv.reader(path.open(), delimiter='\t'):
        if not fields or fields[0].startswith('#'):
            continue
        repeat, row, n, _, _, _, a, b = fields
        if row not in ROWS or repeat in out[row]:
            raise ValueError('unexpected or duplicate row/repetition')
        n, a, b = int(n), int(a), int(b)
        if n <= 0 or b <= a:
            raise ValueError('invalid raw instruction counts')
        out[row][repeat] = (n, Fraction(b-a, n))
    if any(set(runs) != {'1', '2', '3'} for runs in out.values()):
        raise ValueError('every row needs exactly three repetitions')
    return out


def compare(base, candidate):
    a, b = read(base/'ir.tsv'), read(candidate/'ir.tsv')
    result = {}
    for row in sorted(ROWS):
        counts = {n for n, _ in a[row].values()}
        if len(counts) != 1 or counts != {n for n, _ in b[row].values()}:
            raise ValueError('iteration count changed')
        old, new = (statistics.median(value for _, value in runs[row].values()) for runs in (a,b))
        delta = (new/old-1)*100
        result[row] = dict(base=float(old), candidate=float(new),
                           delta_percent=float(delta), passed=abs(delta) <= Fraction(5,100))
    artifacts = {}
    for label, directory in [('base',base), ('candidate',candidate)]:
        artifacts[label] = {}
        for name in ('nelisp', 'runtime.dump', 'ir.tsv'):
            with (directory/name).open('rb') as stream:
                artifacts[label][name] = hashlib.file_digest(stream, 'sha256').hexdigest()
    return dict(rows=result, artifacts=artifacts, passed=all(r['passed'] for r in result.values()))


if __name__ == '__main__':
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument('base', type=Path)
    p.add_argument('candidate', type=Path)
    p.add_argument('--report', type=Path, required=True)
    a = p.parse_args()
    result = compare(a.base, a.candidate)
    a.report.write_text(json.dumps(result,indent=2)+'\n')
    print(json.dumps(result['rows'],indent=2))
    raise SystemExit(not result['passed'])
