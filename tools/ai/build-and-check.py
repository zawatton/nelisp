#!/usr/bin/env python3
"""Build, bake the dump, run par rows and list only the failures that are new.

  python3 tools/ai/build-and-check.py --save-base          # keep the current runtime as the base
  python3 tools/ai/build-and-check.py --row par-NAME ...   # named rows
  python3 tools/ai/build-and-check.py                      # every row, in parallel shards

Stages: build (make standalone-reader-dynamic), bake (bake-runtime-dump), rows,
base.  The first stage that fails ends the run with its last log lines.
The base is a second binary and dump (build/base/, or --base-binary and
--base-dump).  Only rows that fail on the new dump are run on the base; a row
is a new failure when it passes there, and it still fails when run again alone.
Without a base every failure is listed.
Exit code: 0 no new failure, 1 new failures, 2 a stage failed or wrong use.
"""
import argparse
from concurrent.futures import ThreadPoolExecutor
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile

ROOT = Path(__file__).resolve().parents[2]
RUNNER = Path(__file__).resolve().parent / 'selfgate' / 'run-par-dump-rows.py'
TAIL = 20


class StageFailed(Exception):
    def __init__(self, stage, log):
        lines = log.read_text(errors='replace').splitlines()[-TAIL:]
        super().__init__(f'stage {stage} failed; last lines of {log}:\n' + '\n'.join(x[:300] for x in lines))


def say(text):
    print(text, flush=True)


def stage(name, command, log, env=None, cwd=None):
    say(f'# {name}: {log}')
    with log.open('wb') as stream:
        done = subprocess.run(command, cwd=cwd, env=env, stdin=subprocess.DEVNULL,
                              stdout=stream, stderr=subprocess.STDOUT)
    if done.returncode:
        raise StageFailed(name, log)


def passed(result):
    return result['matches_gnu'] and result['exit'] == 0 and result['completed']


def run_rows(name, rows, shards, binary, dump, root, out):
    """Run ROWS in SHARDS parallel runners; {row: result}."""
    cpus = f'0-{(os.cpu_count() or 1) - 1}'
    env = dict(os.environ, SELFGATE_CPUS=os.environ.get('SELFGATE_CPUS', cpus))
    shards = max(1, min(shards, len(rows)))

    def one(index):
        tag = f'{name}-{index}'
        command = [sys.executable, str(RUNNER), '--tag', tag, '--root', str(root), '--binary', str(binary),
                   '--dump', str(dump), '--evidence', str(out / 'evidence')]
        for row in rows[index::shards]:
            command += ['--row', row]
        stage(f'{name} shard {index + 1}/{shards}', command, out / f'{tag}.log', env)
        return json.loads((out / 'evidence' / tag / 'summary.json').read_text())

    results = {}
    with ThreadPoolExecutor(shards) as pool:
        for summary in pool.map(one, range(shards)):
            results.update(summary)
    missing = set(rows) - set(results)
    if missing:
        raise SystemExit(f'build-and-check: rows without a result: {", ".join(sorted(missing))}')
    return results


def all_rows(root):
    done = subprocess.run([sys.executable, str(RUNNER), '--root', str(root), '--list-excluded'],
                          capture_output=True, text=True, check=True)
    excluded = set(done.stdout.split())
    return [p.stem for p in sorted((root / 'test').glob('par-*.el')) if p.stem not in excluded]


def loads(binary, dump, root):
    """True when DUMP loads in BINARY: a dump belongs to the binary that baked it."""
    with tempfile.TemporaryDirectory() as home:
        env = dict(os.environ, HOME=home, NELISP_HOME=str(root), LC_ALL='C.UTF-8')
        done = subprocess.run([str(binary), '--cold-load-from', str(dump), '--eval',
                               '(progn (nemacs-runtime-dump-reinit) (princ "BASE-PAIR-OK\\n") (kill-emacs 0))'],
                              cwd=home, env=env, stdin=subprocess.DEVNULL, capture_output=True, timeout=180)
    return done.returncode == 0 and b'BASE-PAIR-OK' in done.stdout


def copy_pair(binary, dump, directory):
    """Copy a runtime (with its .cold companions) and its dump into DIRECTORY."""
    directory.mkdir(parents=True, exist_ok=True)
    for source, name in ((binary, 'nelisp'), (dump, 'nemacs-runtime.dump')):
        shutil.copy2(source, directory / name)
    for suffix in ('.cold', '.cold.digest'):
        companion = Path(f'{binary}{suffix}')
        (directory / f'nelisp{suffix}').unlink(missing_ok=True)
        if companion.exists():
            shutil.copy2(companion, directory / f'nelisp{suffix}')


def main():
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument('--row', action='append', default=[], help='run this par row (repeatable; default: all)')
    parser.add_argument('--shards', type=int, default=os.cpu_count() or 1, help='parallel runners (default: CPUs)')
    parser.add_argument('--root', type=Path, default=ROOT)
    parser.add_argument('--binary', type=Path, help='runtime under test (default target/nelisp-dynamic)')
    parser.add_argument('--dump', type=Path, help='dump to bake (default build/nemacs-runtime.dump)')
    parser.add_argument('--base-binary', type=Path)
    parser.add_argument('--base-dump', type=Path)
    parser.add_argument('--save-base', action='store_true',
                        help='store the current binary and dump in build/base and stop')
    parser.add_argument('--no-build', action='store_true', help='use the binary as it is')
    parser.add_argument('--no-bake', action='store_true', help='use the dump as it is')
    parser.add_argument('--no-force', action='store_true', help='let the build reuse its cache')
    parser.add_argument('--out', type=Path, help='logs and evidence (default build/build-and-check)')
    args = parser.parse_args()
    root = args.root.resolve()
    binary = (args.binary or root / 'target/nelisp-dynamic').resolve()
    dump = (args.dump or root / 'build/nemacs-runtime.dump').resolve()
    out = (args.out or root / 'build/build-and-check').resolve()
    saved = root / 'build/base'
    if args.save_base:
        candidates = [binary] if args.binary else [binary, root / 'target/nelisp']
        if not dump.exists():
            parser.error(f'no dump at {dump}')
        current = next((b for b in candidates if b.exists() and loads(b, dump, root)), None)
        if current is None:
            parser.error(f'{dump} loads in none of: {", ".join(map(str, candidates))}')
        copy_pair(current, dump, saved)
        say(f'base saved from {current} and {dump} into {saved}')
        return 0
    base = None
    if args.base_binary or args.base_dump:
        if not (args.base_binary and args.base_dump):
            parser.error('--base-binary and --base-dump go together: a dump only loads in its own binary')
        base = (args.base_binary.resolve(), args.base_dump.resolve())
    elif (saved / 'nelisp').exists() and (saved / 'nemacs-runtime.dump').exists():
        base = (saved / 'nelisp', saved / 'nemacs-runtime.dump')
    if base:
        for path in base:
            if not path.exists():
                parser.error(f'no base file {path}')
        if base[1] == dump and not args.no_bake or base[0] == binary and not args.no_build:
            parser.error('the base would be overwritten by this run; save it elsewhere (--save-base)')
    if args.shards < 1:
        parser.error('--shards must be positive')
    rows = list(dict.fromkeys(args.row)) or all_rows(root)
    unknown = set(rows) - set(all_rows(root))
    if unknown or not rows:
        parser.error(f'unknown or excluded rows: {", ".join(sorted(unknown)) or "none found"}')
    out.mkdir(parents=True, exist_ok=True)
    env = dict(os.environ, LANG='C.UTF-8', LC_ALL='C.UTF-8')
    if not args.no_build:
        command = ['make', 'standalone-reader-dynamic', f'NELISP_BUILD_EMACS={os.environ.get("EMACS") or "emacs"}']
        if not args.no_force:
            command.append('NELISP_STANDALONE_FORCE_REBUILD=1')
        stage('build', command, out / 'build.log', env, root)
    if not binary.exists():
        parser.error(f'no binary at {binary}')
    if not args.no_bake:
        stage('bake', ['make', '-f', 'mk/emacs-lib.mk', 'bake-runtime-dump', f'NELISP_BIN={binary}',
                       f'NEMACS_RUNTIME_DUMP={dump}', f'EMACS={os.environ.get("EMACS") or "emacs"} --batch'],
              out / 'bake.log', env, root)
    if not dump.exists():
        parser.error(f'no dump at {dump}')
    results = run_rows('rows', rows, args.shards, binary, dump, root, out)
    failed = sorted(row for row, result in results.items() if not passed(result))
    say(f'# {len(rows)} rows, {len(failed)} fail')
    old, flaky = [], []
    if failed and base:
        before = run_rows('base', failed, args.shards, *base, root, out)
        old = [row for row in failed if not passed(before[row])]
        new = [row for row in failed if passed(before[row])]
        if new:
            again = run_rows('again', new, 1, binary, dump, root, out)
            flaky = [row for row in new if passed(again[row])]
    new = [row for row in failed if row not in old and row not in flaky]
    if old:
        say(f'# {len(old)} fail on the base too (not listed)')
    if flaky:
        say(f'# passed when run alone (load flakiness): {" ".join(flaky)}')
    if not base and failed:
        say('# no base: every failure is listed')
    for row in new:
        result = results[row]
        difference = next((f'line {i + 1}: GNU {b[:80]!r} here {a[:80]!r}'
                           for i, (a, b) in enumerate(zip(result['actual'], result['expected'])) if a != b),
                          f'{result["actual_rows"]} of {result["expected_rows"]} lines')
        say(f'NEW FAILURE {row}: exit={result["exit"]} {difference}')
    say(f'# new failures: {len(new)}')
    return 1 if new else 0


if __name__ == '__main__':
    try:
        sys.exit(main())
    except StageFailed as error:
        print(f'build-and-check: {error}', file=sys.stderr)
        sys.exit(2)
