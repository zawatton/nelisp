#!/usr/bin/env python3
"""Capture/validate a fresh base cohort without changing the +0.3% budget.

Both cohorts use this checkout's harness and one exclusive fixture pathname.
The base runtime/source identity, inputs, raw counters and complete ordered row
set are checked before a control can replace the historical machine snapshot.
"""
import argparse
import hashlib
import json
import os
from pathlib import Path
import subprocess
import sys
from datetime import datetime, timezone

ROOT = Path(__file__).resolve().parents[3]
FORMAT = 'selfgate-ir-control-v1'


def digest(path):
    with Path(path).open('rb') as stream:
        return hashlib.file_digest(stream, 'sha256').hexdigest()


def harness_digest():
    paths = list((ROOT / 'tools/ai/selfgate').glob('*'))
    paths += [ROOT / 'tools/ai/word-heap-frames-ir-probe.el', ROOT / 'tools/ai/lane-selfgate.sh']
    paths += list((ROOT / 'bench/custom-rows').glob('*'))
    hashes = [(str(path.relative_to(ROOT)), digest(path)) for path in sorted(paths)
              if path.is_file() and path.suffix in ('.el', '.sh', '.py', '.c', '.tsv', '.txt')]
    return hashlib.sha256(json.dumps(hashes, separators=(',', ':')).encode()).hexdigest()


def configuration():
    work = os.environ.get('MEASURE_IR_WORK_DIR')
    if not work:
        raise ValueError('fresh controls require MEASURE_IR_WORK_DIR (an identical exclusive pathname)')
    skk = os.environ.get('SELFGATE_DDSKK')
    inputs = []
    if skk:
        inputs = [(p.name, digest(p)) for p in sorted(Path(skk).iterdir())
                  if p.is_file() and p.suffix in ('.el', '.elc')]
    return dict(work_dir=str(Path(work).resolve()), backend=os.environ.get('SELFGATE_IR_BACKEND', 'pmc'),
                cpus=os.environ.get('SELFGATE_CPUS', '0-3'), home=os.environ.get('HOME'),
                path_sha256=hashlib.sha256(os.environ.get('PATH', '').encode()).hexdigest(),
                ddskk=skk, ddskk_realpath=str(Path(skk).resolve()) if skk else None,
                ddskk_sha256=hashlib.sha256(json.dumps(inputs).encode()).hexdigest(),
                ldsw_mode=os.environ.get('SELFGATE_LDSW_MODE'),
                ncml_disable_jit=os.environ.get('SELFGATE_NCML_DISABLE_JIT'),
                nc_workload=os.environ.get('SELFGATE_NC_WORKLOAD'),
                nc_tier=os.environ.get('SELFGATE_NC_TIER'))


def expected_rows():
    result = []
    for line in (ROOT / 'tools/ai/selfgate/ir-baseline.tsv').read_text().splitlines():
        if line and not line.startswith('#'):
            row, count, old, *_ = line.split('\t')
            result.append((row, int(count), old))
    return result


def parse_rows(text, expected):
    if not isinstance(text, str):
        raise ValueError('raw counters must be TSV text')
    rows = []
    for line in text.splitlines():
        if not line or line.startswith('#'):
            continue
        fields = line.split('\t')
        if len(fields) != 8:
            raise ValueError('malformed counter record')
        repeat, name, count, old, per, seconds, a, b = fields
        if not all(value.isdecimal() for value in (repeat, count, per, seconds, a, b)):
            raise ValueError('counter fields must be nonnegative decimal integers')
        repeat, count, per, seconds, a, b = map(int, (repeat, count, per, seconds, a, b))
        if repeat != 1 or count <= 0 or per <= 0 or b <= a or (b - a) // count != per:
            raise ValueError('counter arithmetic or repeat mismatch')
        rows.append(dict(name=name, count=count, old=old, per=per, seconds=seconds, a=a, b=b))
    if [(row['name'], row['count'], row['old']) for row in rows] != expected:
        raise ValueError('control must contain every ordered row exactly once, with matching counts')
    return rows


def git(root, *args):
    return subprocess.check_output(['git', *args], cwd=root, text=True).strip()


def runtime_identity(root):
    # Measurement/receipt files may be dirty; the pinned runtime inputs may not.
    dirty = git(root, 'diff', 'HEAD', '--name-only', '--', 'src', 'lisp', 'scripts', 'Makefile', 'mk')
    untracked = git(root, 'ls-files', '--others', '--exclude-standard', '--',
                    'src', 'lisp', 'scripts', 'Makefile', 'mk')
    if dirty or untracked:
        raise ValueError('control runtime sources are dirty: ' + dirty + '\n' + untracked)
    return dict(root=str(root), commit=git(root, 'rev-parse', 'HEAD'),
                tree=git(root, 'rev-parse', 'HEAD^{tree}'),
                binary_path=str((root / 'target/nelisp').resolve()),
                dump_path=str((root / 'build/nemacs-runtime.dump').resolve()),
                binary_sha256=digest(root / 'target/nelisp'),
                dump_sha256=digest(root / 'build/nemacs-runtime.dump'))


def validate(record, base):
    if not isinstance(record, dict) or record.get('format') != FORMAT or record.get('complete') is not True:
        raise ValueError('incomplete/unknown control manifest')
    if not isinstance(record.get('runtime'), dict) or not isinstance(record['runtime'].get('root'), str):
        raise ValueError('control runtime identity is missing')
    identity = runtime_identity(Path(record['runtime']['root']))
    if identity != record['runtime']:
        raise ValueError('control source or artifact identity changed')
    if identity['commit'] != base:
        raise ValueError('control commit differs from the requested base')
    if record['harness_sha256'] != harness_digest():
        raise ValueError('measurement harness changed')
    if record['configuration'] != configuration():
        raise ValueError('measurement inputs/configuration changed')
    rows = parse_rows(record['raw_tsv'], expected_rows())
    return rows


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    commands = parser.add_subparsers(dest='command', required=True)
    capture = commands.add_parser('capture')
    capture.add_argument('tree', type=Path)
    capture.add_argument('output', type=Path)
    check = commands.add_parser('validate')
    check.add_argument('manifest', type=Path)
    check.add_argument('base')
    args = parser.parse_args()
    if args.command == 'validate':
        base = git(ROOT, 'rev-parse', args.base + '^{commit}')
        rows = validate(json.loads(args.manifest.read_text()), base)
        for row in rows:
            print(row['name'], row['count'], row['per'], sep='\t')
        return
    root = args.tree.resolve()
    if args.output.exists():
        raise ValueError('control output already exists; preserve it and choose a new name')
    identity = runtime_identity(root)
    signature, config = harness_digest(), configuration()
    env = dict(os.environ, MEASURE_IR_TREE=str(root), NELISP_HOME=str(root),
               MEASURE_IR_ORG_SCALE='1', MEASURE_IR_ALLOW_MISSING='0',
               MEASURE_IR_WINDOW_DEADLINE='2700')
    env.pop('SELFGATE_IR_KEEP_WORK', None)
    args.output.parent.mkdir(parents=True, exist_ok=True)
    raw, log = args.output.with_suffix('.tsv'), args.output.with_suffix('.log')
    with raw.open('x') as stdout, log.open('x') as stderr:
        result = subprocess.run(['bash', str(ROOT / 'tools/ai/selfgate/measure-ir.sh'), '1'],
                                cwd=ROOT, env=env, stdin=subprocess.DEVNULL, stdout=stdout, stderr=stderr)
    if result.returncode:
        raise ValueError(f'control measurement failed ({result.returncode}); see {log}')
    record = dict(format=FORMAT, complete=True, runtime=identity, harness_sha256=signature,
                  configuration=config, date=datetime.now(timezone.utc).isoformat(), raw_tsv=raw.read_text())
    rows = validate(record, identity['commit'])
    args.output.write_text(json.dumps(record, indent=2) + '\n')
    print(f'control: {len(rows)} rows; commit={identity["commit"]}; manifest={args.output}')


if __name__ == '__main__':
    try:
        main()
    except (ValueError, KeyError, OSError, subprocess.CalledProcessError) as error:
        print(f'control-ir: {error}', file=sys.stderr)
        sys.exit(2)
