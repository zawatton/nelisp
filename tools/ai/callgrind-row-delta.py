#!/usr/bin/env python3
"""Compare all Ir owners of a self-gate row, subtracting its N=0 profiles.

Unlike callgrind_annotate's cumulative display threshold, this reads every
function. Context clones are merged after resolving zero-sized ELF symbols
with nm. Inclusive counts include each context's outgoing edges; recursive
activations can therefore exceed the row total and must not be added together.
Owner TSVs have NAME and numeric FX row ID columns, e.g. from nelisp-nc--table.
Both nc_ID bodies and their generated nc_d_ID guarded direct entries keep
the GNU row name, including when the profiler reports an interior address.
"""
import argparse
import bisect
import collections
from pathlib import Path
import re
import subprocess


def profile(path, binary):
    symbols = []
    for line in subprocess.check_output(['nm', '-n', str(binary)], text=True).splitlines():
        match = re.fullmatch(r'([0-9a-f]+)\s+[Tt]\s+(\S+)', line)
        if match:
            symbols.append((int(match[1], 16), match[2]))
    addresses = [address for address, _ in symbols]
    names = {}
    costs = collections.defaultdict(lambda: [0, 0])
    current = None
    edge = False
    total = None
    positions = 1
    ir_index = 0
    for line in profile_lines(path):
        if line.startswith('positions:'):
            positions = len(line.split()) - 1
        elif line.startswith('events:'):
            ir_index = line.split()[1:].index('Ir')
        elif line.startswith('summary:'):
            total = int(line.split()[1 + ir_index])
        elif line.startswith(('fn=', 'cfn=')):
            value = line.split('=', 1)[1]
            match = re.fullmatch(r'\((\d+)\)(?: (.*))?', value)
            if match:
                key = match[1]
                if match[2] is not None:
                    names[key] = match[2]
            else:
                key = value
                names[key] = value
            if line.startswith('fn='):
                current, edge = key, False
        elif line.startswith('calls='):
            edge = True
        elif current is not None and re.match(r'^(?:0x[0-9a-fA-F]+|\d+|[+*-]\d*) ', line):
            fields = line.split()
            amount = int(fields[positions + ir_index])
            costs[current][1] += amount
            if not edge:
                costs[current][0] += amount
            edge = False
    if total is None or sum(value[0] for value in costs.values()) != total:
        raise ValueError(f'{path}: self Ir sum differs from summary (incomplete profile?)')
    result = collections.defaultdict(lambda: [0, 0])
    for key, values in costs.items():
        name = re.sub(r"'\d+$", '', names[key])
        if name.startswith('0x') and addresses[0] <= int(name, 16) <= addresses[-1]:
            address = int(name, 16)
            start, name = symbols[bisect.bisect_right(addresses, address) - 1]
            if address != start:
                name += f'+0x{address - start:x}'
        for index in range(2):
            result[name][index] += values[index]
    return total, result


def profile_lines(path):
    """Keep profile text bounded by one line, independent of row duration."""
    with Path(path).open() as stream:
        for line in stream:
            yield line.rstrip('\n')


def owners(path):
    if path is None:
        return {}
    return {'nc_' + fields[1]: fields[0] for line in Path(path).read_text().splitlines()
            if len(fields := line.split()) == 2 and fields[1].isdigit()}


def owner(name, owner_names):
    match = re.fullmatch(r'nc_(d_)?(\d+)(\+0x[0-9a-f]+)?', name)
    if match and (row := owner_names.get('nc_' + match[2])):
        offset = match[3] or ''
        if match[1]:
            return f'AOT:{row} [nc_d_{match[2]}]{offset}'
        return 'FX:' + row + offset
    if name.startswith('wf_bytecode_'):
        return 'VM:' + name
    return 'runtime:' + name


def slope(nonzero, zero, binary, owner_names):
    total, values = profile(nonzero, binary)
    zero_total, setup = profile(zero, binary)
    result = collections.defaultdict(lambda: [0, 0])
    for name in values.keys() | setup.keys():
        label = owner(name, owner_names)
        for index in range(2):
            result[label][index] += values[name][index] - setup[name][index]
    return total - zero_total, result


def ranked_names(base, candidate, column, order):
    def change(name):
        value = candidate[name][column] - base[name][column]
        return abs(value) if order == 'absolute' else value
    return sorted(base.keys() | candidate.keys(), key=change, reverse=order != 'decrease')


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for side in ('base', 'candidate'):
        parser.add_argument(f'--{side}', required=True, type=Path, help='N>0 Callgrind file')
        parser.add_argument(f'--{side}-zero', required=True, type=Path, help='N=0 Callgrind file')
        parser.add_argument(f'--{side}-binary', required=True, type=Path)
        parser.add_argument(f'--{side}-owners', type=Path)
    parser.add_argument('--iterations', type=int, default=1)
    parser.add_argument('--top', type=int, default=15)
    parser.add_argument('--order', choices=('increase', 'decrease', 'absolute'), default='increase')
    args = parser.parse_args()
    if args.iterations <= 0:
        parser.error('--iterations must be positive')
    tables = []
    for side in ('base', 'candidate'):
        total, data = slope(getattr(args, side), getattr(args, side + '_zero'),
                            getattr(args, side + '_binary'),
                            owners(getattr(args, side + '_owners')))
        tables.append((total, data))
    (bt, base), (ct, candidate) = tables
    print(f'# row Ir: {bt / args.iterations:.2f} -> {ct / args.iterations:.2f}'
          f' ({(ct / bt - 1) * 100:+.3f}%)')
    for column, label in ((0, 'self'), (1, 'inclusive')):
        print(f'# top {args.top} {args.order} deltas sorted by {label} Ir')
        print('owner\tbase_self\tcandidate_self\tdelta_self\tbase_inclusive\tcandidate_inclusive\tdelta_inclusive')
        names = ranked_names(base, candidate, column, args.order)
        for name in names[:args.top]:
            b, c = base[name], candidate[name]
            values = (b[0], c[0], c[0]-b[0], b[1], c[1], c[1]-b[1])
            print(name, *(f'{value / args.iterations:.2f}' for value in values), sep='\t')


if __name__ == '__main__':
    main()
