#!/usr/bin/env python3
"""Compare function-inclusive Ir in two pairs of Callgrind profiles.

Example (N=2000 minus N=0, on each artifact):
  python3 tools/ai/rxnative/callgrind-diff.py --n 2000 \
    --pin-bin PIN/target/nelisp --candidate-bin target/nelisp \
    --pin PIN/sm-0.cg PIN/sm-2000.cg \
    --candidate CAND/sm-0.cg CAND/sm-2000.cg --match 'rx_|nc_4787'

Profiles must use --dump-instr=no and record only Ir. Anonymous executable
addresses are resolved against each binary's own nm table (a saved copy is OK). Inclusive cost
is self plus outgoing call costs, as in callgrind_annotate --inclusive=yes;
recursive contexts are combined, so inclusive totals are not additive.
Supply --pin-rows and --candidate-rows with each artifact's own generated
metadata to compare Lisp function names even when native IDs were renumbered.
Unlisted runtime IDs keep their numeric labels; the supplied tables must have
nonempty, unique IDs. Omitting both options preserves numeric comparisons.
Input is streamed: no annotated copy or instruction dump is needed.
"""
import argparse
import bisect
from collections import Counter
from pathlib import Path
import re
import subprocess


def symbols(binary):
    rows = []
    for line in subprocess.check_output(['nm', '-n', str(binary)], text=True).splitlines():
        fields = line.split()
        if len(fields) == 3 and fields[1] in 'tT':
            rows.append((int(fields[0], 16), fields[2]))
    if not rows:
        raise ValueError(f'no text symbols: {binary}')
    return [r[0] for r in rows], rows


def row_names(paths):
    """Read the generated native row IDs for one specific artifact."""
    names = {}
    for path in paths:
        found = re.findall(r'^    \(([^()\s]+) (\d+) ', path.read_text(), re.M)
        if not found:
            raise ValueError(f'no native rows: {path}')
        for name, ident in found:
            ident = int(ident)
            if ident in names:
                raise ValueError(f'duplicate native row ID {ident}: {path}')
            names[ident] = name
    return names


def native_label(name, native_rows):
    match = re.fullmatch(r'nc_(d_)?(\d+)', name)
    if match and int(match[2]) in native_rows:
        return f'nc{"_d" if match[1] else ""}:{native_rows[int(match[2])]}'
    return name


def profile(path, binary, table, native_rows=None):
    native_rows = native_rows or {}
    addresses, rows = table
    objects, names = {}, {}
    obj = called_obj = current = None
    inclusive, calls = Counter(), Counter()
    pending = None
    events = complete = False
    positions = 1
    executable = binary.resolve()
    executable_name = binary.name
    with path.open() as stream:
        for line in stream:
            if line.startswith('cmd:'):
                # Callgrind prints the original executable before its options.
                command = Path(line[4:].strip().split(' --', 1)[0])
                executable_name = command.name
            if line.startswith('positions:'):
                positions = len(line.split()) - 1
            if line.startswith('events:'):
                if line.split() != ['events:', 'Ir']:
                    raise ValueError(f'expected only Ir: {path}')
                events = True
            if line.startswith('totals:'):
                complete = True
            match = re.match(r'(c?ob|c?fn)=\((\d+)\)(?: (.*))?$', line.rstrip())
            if match:
                kind, ident, label = match.groups()
                if kind.endswith('ob'):
                    if label is not None:
                        objects[ident] = label
                    if kind == 'ob':
                        obj = objects[ident]
                    else:
                        called_obj = objects[ident]
                else:
                    if label is not None:
                        name = label.split("'")[0]
                        owner = obj if kind == 'fn' else called_obj or obj
                        if name.startswith('0x') and owner and (Path(owner).resolve() == executable or
                                                               Path(owner).name == executable_name):
                            index = bisect.bisect_right(addresses, int(name, 16)) - 1
                            if index >= 0:
                                name = rows[index][1]
                        names[ident] = native_label(name, native_rows)
                    if kind == 'fn':
                        current = names[ident]
                        called_obj = obj
                        pending = None
                    else:
                        callee = names[ident]
                continue
            if line.startswith('calls='):
                pending = (callee, int(line[6:].split()[0]))
            elif re.match(r'^[+*\-0-9]', line):
                if current is None:
                    raise ValueError(f'cost without function: {path}')
                inclusive[current] += int(line.split()[positions])
                if pending is not None:
                    calls[pending[0]] += pending[1]
                    pending = None
    if not (events and complete):
        raise ValueError(f'incomplete Callgrind profile: {path}')
    return inclusive, calls


def difference(paths, binary, n, native_rows=None):
    table = symbols(binary)
    zero, full = [profile(path, binary, table, native_rows) for path in paths]
    return tuple({k: (b[k] - a[k]) / n for k in a.keys() | b.keys()}
                 for a, b in zip(zero, full))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--n', type=int, required=True)
    parser.add_argument('--pin-bin', type=Path, required=True)
    parser.add_argument('--candidate-bin', type=Path, required=True)
    parser.add_argument('--pin', type=Path, nargs=2, required=True, metavar=('ZERO', 'N'))
    parser.add_argument('--candidate', type=Path, nargs=2, required=True, metavar=('ZERO', 'N'))
    parser.add_argument('--pin-rows', type=Path, action='append',
                        help='generated row metadata for the pin; repeat for multiple tables')
    parser.add_argument('--candidate-rows', type=Path, action='append',
                        help='generated row metadata for the candidate; repeat for multiple tables')
    parser.add_argument('--match', default='')
    args = parser.parse_args()
    if args.n <= 0:
        parser.error('--n must be positive')
    if bool(args.pin_rows) != bool(args.candidate_rows):
        parser.error('--pin-rows and --candidate-rows must be supplied together')
    pin_rows = row_names(args.pin_rows) if args.pin_rows else None
    candidate_rows = row_names(args.candidate_rows) if args.candidate_rows else None
    pin, candidate = [difference(paths, binary, args.n, rows) for paths, binary, rows in
                      ((args.pin, args.pin_bin, pin_rows),
                       (args.candidate, args.candidate_bin, candidate_rows))]
    names = pin[0].keys() | candidate[0].keys()
    pattern = re.compile(args.match)
    names = sorted((k for k in names if pattern.search(k)),
                   key=lambda k: abs(candidate[0].get(k, 0) - pin[0].get(k, 0)), reverse=True)
    print('function\tpin_inclusive\tcandidate_inclusive\tdelta\tpin_calls\tcandidate_calls')
    for name in names:
        a, b = pin[0].get(name, 0), candidate[0].get(name, 0)
        print(f'{name}\t{a:.3f}\t{b:.3f}\t{b-a:+.3f}\t'
              f'{pin[1].get(name, 0):.3f}\t{candidate[1].get(name, 0):.3f}')


if __name__ == '__main__':
    main()
