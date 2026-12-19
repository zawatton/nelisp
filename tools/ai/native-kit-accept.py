#!/usr/bin/env python3
"""Accept pure moves with authenticated source checksums and calibrated dump noise.

This is deliberately a structural noise check, not graph isomorphism. It
requires identical ordered forms/arena and all executable bytes outside three
authenticated source-derived fields.
No transformed image is written. Use under ulimit -v 8388608.
"""
import argparse
import importlib.util
import json
from pathlib import Path
import sys

exe_spec = importlib.util.spec_from_file_location(
    "executable", Path(__file__).with_name("native-kit-executable.py"))
exe = importlib.util.module_from_spec(exe_spec)
exe_spec.loader.exec_module(exe)

spec = importlib.util.spec_from_file_location(
    'dump_diff', Path(__file__).with_name('native-kit-dump-diff.py'))
diff = importlib.util.module_from_spec(spec)
spec.loader.exec_module(diff)


def identical(a, b):
    with open(a, 'rb') as left, open(b, 'rb') as right:
        while True:
            x, y = left.read(65536), right.read(65536)
            if x != y:
                return False
            if not x:
                return True


def validate(profile, report, derived_trailer=False):
    """Reject new region/kind families; ordering and multiplicity may vary."""
    errors = []
    def family(label):
        # Raw scratch/cons first words are not Lisp type tags. Their exact
        # low bits stay in the report, but placement permutations must not
        # manufacture a new semantic type. Hash backing roles form one kind.
        if label.startswith('arena.block-tag-'):
            return 'arena.ordinary-block'
        if label.startswith('arena.hash-'):
            return 'arena.hash-storage'
        return label

    if len(profile['sections']) != len(report['sections']):
        return ['section count changed']
    for old, new in zip(profile['sections'], report['sections']):
        if derived_trailer and old['name'] == new['name'] == 'trailer':
            continue
        if old['name'] != new['name']:
            errors.append('section order changed')
            continue
        previous = {family(x) for pair in old['categories'] for x in pair.split(' / ')}
        current = {family(x) for pair in new['categories'] for x in pair.split(' / ')}
        added = current - previous
        if added:
            errors.append(f"{new['name']}: new byte kinds {sorted(added)}")
        if abs(new['length_delta']) > abs(old['length_delta']):
            errors.append(f"{new['name']}: larger length delta")
    # Exact sizes/counts remain diagnostics: a different amount of retained
    # garbage is already observed in base-vs-base bakes. Require the same raw
    # first-word kinds in the neutral multiset remainder, in either direction.
    previous = {k.split('tag=')[1] for side in ('left_only', 'right_only')
                for k in profile[side]['kinds']}
    for side in ('left_only', 'right_only'):
        for kind in report[side]['kinds']:
            if kind.split('tag=')[1] not in previous:
                errors.append(f'{side}: uncalibrated {kind}')
    return errors


def merge_profiles(profiles):
    """Union observed kinds; retain the largest OBSERVED count/delta only."""
    import copy
    result = copy.deepcopy(profiles[0])
    for profile in profiles[1:]:
        for dst, src in zip(result['sections'], profile['sections']):
            if dst['name'] != src['name']:
                raise ValueError('calibration section mismatch')
            dst['categories'].update(src['categories'])
            if abs(src['length_delta']) > abs(dst['length_delta']):
                dst['length_delta'] = src['length_delta']
        for side in ('left_only', 'right_only'):
            for kind, count in profile[side]['kinds'].items():
                result[side]['kinds'][kind] = max(count, result[side]['kinds'].get(kind, 0))
    return result


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('profile', type=Path, help='base-vs-base classifier JSON')
    parser.add_argument('left', type=Path, help='evidence directory')
    parser.add_argument('right', type=Path, help='evidence directory')
    parser.add_argument('--report', type=Path, required=True)
    parser.add_argument('--calibration', action='append', type=Path, default=[],
                        help='additional unchanged-base classifier report')
    parser.add_argument('--source-root', type=Path,
                        help='candidate source checkout; authenticated against its capture')
    args = parser.parse_args()
    for name in (('forms.el', 'arena.el') if args.source_root else ('forms.el', 'nelisp')):
        if not identical(args.left / name, args.right / name):
            print(f'FAIL: {name} differs; no dump-noise exception for code', file=sys.stderr)
            return 1
    executable = None
    if args.source_root:
        executable = exe.compare(args.left, args.right, args.source_root)
        # The only trailer exception is the verified executable's own raw digest.
        for directory, side in ((args.left, 'left'), (args.right, 'right')):
            data, sections, _, _ = diff.image(directory / 'nelisp.cold')
            _, start, end = next(s for s in sections if s[0] == 'trailer')
            expected = bytes.fromhex(executable[side]['digest']['value'])
            if end-start != 48 or data[start+16:end] != expected:
                raise ValueError('cold trailer does not carry authenticated binary digest')
            data.close()
    profiles = [json.loads(p.read_text()) for p in [args.profile, *args.calibration]]
    if any(not p['sections'][3]['equal'] for p in profiles):
        raise ValueError('calibrations must have identical build-digest trailers')
    profile = merge_profiles(profiles)
    report = diff.compare(args.left / 'nelisp.cold', args.right / 'nelisp.cold')
    errors = validate(profile, report, derived_trailer=bool(executable))
    report['executable'] = executable
    report['acceptance_errors'] = errors
    args.report.write_text(json.dumps(report, indent=2) + '\n')
    passed = ('ordered forms/arena, source-derived executable slots' if executable
              else 'forms, exact executable')
    print('native-kit: ' + ('FAIL ' + '; '.join(errors[:6]) if errors
                            else 'PASS ' + passed + ', calibrated dump noise'))
    return bool(errors)


if __name__ == '__main__':
    sys.exit(main())
