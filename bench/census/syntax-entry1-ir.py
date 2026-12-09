#!/usr/bin/env python3
"""Report total and largest exclusive per-step Callgrind deltas."""

import argparse
import importlib.util
from collections import Counter
from pathlib import Path

parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument('profiles', type=Path)
parser.add_argument('--root', type=Path, default=Path.cwd())
parser.add_argument('--binary', type=Path, default=Path('target/nelisp'))
args = parser.parse_args()

spec = importlib.util.spec_from_file_location(
    'profile_delta', args.root / 'bench/custom-rows/profile-delta.py')
profile_delta = importlib.util.module_from_spec(spec)
spec.loader.exec_module(profile_delta)

def total(path):
    with path.open() as stream:
        return next(int(line.split()[1]) for line in stream if line.startswith('summary:'))

def functions(path, symbols):
    totals = Counter()
    for (obj, file, name, line), events in profile_delta.read_profile(path, symbols).items():
        totals[obj, file, name] += events
    return totals

print('workload\truntime\tkind\tIr_per_step\tfunction\tsource')
for engine in ('gnu', 'nelisp'):
    starts = sorted(args.profiles.glob(f'{engine}-*-0'))
    if not starts:
        continue
    symbols = (profile_delta.native_symbols(args.binary, args.root)
               if engine == 'nelisp' else None)
    for start in starts:
        prefix = start.name[:-1]
        row = prefix[len(engine) + 1:-1]
        for end in sorted(args.profiles.glob(prefix + '*')):
            suffix = end.name[len(prefix):]
            if not suffix.isdecimal() or suffix == '0' or end.stat().st_size == 0:
                continue
            repetitions = int(suffix)
            print(f'{row}\t{engine}\ttotal\t{(total(end) - total(start)) // repetitions}\t-\t-')
            low = functions(start, symbols)
            high = functions(end, symbols)
            for (obj, file, name), ir in (high - low).most_common(12):
                print(f'{row}\t{engine}\texclusive\t{ir // repetitions}\t{name}\t{file}')
