#!/usr/bin/env python3
"""Run GNU Emacs's own test files on GNU batch and on the runtime.

One process per file and side, as GNU's test/Makefile runs them: LANG=C,
HOME=/nonexistent, EMACS_TEST_DIRECTORY and -L naming test/, the default
selector.  A process that crashes or hangs is run again without the test it
was in, so the tests after it are still measured.

Results are kept as one JSON file per test file and side under --out, so a
later run can redo a subset and rebuild the table from the rest.
"""
import argparse
import concurrent.futures
import json
import os
import shutil
import signal
import subprocess
import tempfile
import time
from pathlib import Path

HERE = Path(__file__).resolve().parent
ROOT = HERE.parent.parent
RUNNER = HERE / 'gnu-test-run-gnutest3.el'
RESTARTS = 6


def part_files(test_dir, names):
    """Expand NAMES (directories or files relative to test/) to test files."""
    out = []
    for name in names:
        p = test_dir / name
        if p.is_file():
            out.append(name)
        else:
            out += [str(f.relative_to(test_dir)) for f in sorted(p.glob('*.el'))]
    return out


def command(side, args):
    if side == 'gnu':
        return [args.emacs, '-Q', '--batch', '-L', str(args.test_dir),
                '-l', str(RUNNER)]
    form = ('(progn (nemacs-runtime-dump-reinit) '
            f'(push {json.dumps(str(args.test_dir))} load-path) '
            f'(load {json.dumps(str(RUNNER))} nil t t) (kill-emacs 0))')
    return [str(args.binary), '--cold-load-from', str(args.dump), '--eval', form]


def one_process(side, rel, skip, args, timeout):
    work = Path(tempfile.mkdtemp(prefix='gnutest-'))
    env = {k: v for k, v in os.environ.items()
           if k not in ('LC_ALL', 'EMACSLOADPATH', 'EMACSDATA', 'EMACSPATH',
                        'XDG_CONFIG_HOME', 'GREP_OPTIONS')}
    env.update(LANG='C', HOME='/nonexistent', TMPDIR=str(work),
               EMACS_TEST_DIRECTORY=str(args.test_dir),
               GNUTEST_FILE=str(args.test_dir / rel),
               GNUTEST_SKIP='\n'.join(skip), NELISP_HOME=str(ROOT))
    log = work / 'log'
    with log.open('wb') as stream:
        proc = subprocess.Popen(command(side, args), cwd=args.test_dir, env=env,
                                stdin=subprocess.DEVNULL, stdout=stream,
                                stderr=subprocess.STDOUT, start_new_session=True)
        try:
            code = proc.wait(timeout=timeout)
        except subprocess.TimeoutExpired:
            code = 'timeout'
        finally:
            try:
                os.killpg(proc.pid, signal.SIGKILL)
            except ProcessLookupError:
                pass
            proc.wait()
    data = log.read_bytes()[-4_000_000:].decode('utf-8', 'replace')
    shutil.rmtree(work, ignore_errors=True)
    return code, data


def run_file(side, rel, args):
    timeout = args.gnu_timeout if side == 'gnu' else args.timeout
    started = time.monotonic()
    tests, results, problems, load_error, skip = [], {}, [], None, []
    tail = ''
    for _ in range(RESTARTS):
        code, data = one_process(side, rel, skip, args, timeout)
        current, ended = None, False
        for line in data.split('\n'):
            if line.startswith('@@T '):
                if line[4:] not in tests:
                    tests.append(line[4:])
            elif line.startswith('@@S '):
                current = line[4:]
            elif line.startswith('@@R '):
                fields = line[4:].split(' ', 2)
                if len(fields) >= 2:
                    results[fields[0]] = [fields[1], fields[2] if len(fields) > 2 else '']
                    current = None
            elif line.startswith('@@L '):
                load_error = line[4:]
            elif line == '@@E':
                ended = True
        if ended:
            break
        tail = data[-3000:]
        kind = 'timeout' if code == 'timeout' else f'crash {code}'
        culprit = current if current not in skip else None
        problems.append([kind, culprit])
        if culprit is None:
            break
        results[culprit] = ['F', kind]
        skip.append(culprit)
    return {'file': rel, 'tests': tests, 'results': results,
            'load_error': load_error, 'problems': problems, 'tail': tail,
            'seconds': round(time.monotonic() - started, 1)}


def path_for(out, side, rel):
    return out / side / (rel.replace('/', '__') + '.json')


def counts(record, only=None):
    got = [v[0] for k, v in record['results'].items() if only is None or k in only]
    return {s: got.count(s) for s in 'PFXKU'}


def problem_text(record):
    if record['load_error']:
        return 'load error'
    if record['problems']:
        kinds = [k for k, _ in record['problems']]
        return kinds[0] + (f' x{len(kinds)}' if len(kinds) > 1 else '')
    return ''


def table(files, args):
    head = ['file', 'tests', 'passed', 'failed', 'skipped', 'xfail', 'problem']
    lines = ['| ' + ' | '.join(head[:1] + [f'GNU {h}' for h in head[1:]]
                              + [f'here {h}' for h in head[1:]]
                              + ['GNU-passing passed here']) + ' |',
             '|' + '---|' * (2 * len(head))]
    totals = dict.fromkeys(('gnu', 'here', 'gnu_tests', 'here_tests', 'both'), 0)
    for rel in files:
        row = [rel]
        records = {}
        for side in ('gnu', 'runtime'):
            p = path_for(args.out, side, rel)
            if not p.exists():
                row += ['-'] * 6
                continue
            r = records[side] = json.loads(p.read_text())
            c = counts(r)
            row += [len(r['tests']), c['P'], c['F'] + c['U'], c['K'], c['X'],
                    problem_text(r)]
        gnu_passed, both = set(), 0
        if 'gnu' in records:
            gnu_passed = {k for k, v in records['gnu']['results'].items() if v[0] == 'P'}
            totals['gnu'] += len(gnu_passed)
            totals['gnu_tests'] += len(records['gnu']['tests'])
        if 'runtime' in records:
            both = sum(1 for k, v in records['runtime']['results'].items()
                       if v[0] == 'P' and k in gnu_passed)
            totals['both'] += both
            totals['here_tests'] += len(records['runtime']['tests'])
        row.append(both)
        lines.append('| ' + ' | '.join(str(x) for x in row) + ' |')
    summary = (f"Files: {len(files)}.  Tests selected: GNU {totals['gnu_tests']}, "
               f"here {totals['here_tests']}.\n"
               f"Passing on GNU: {totals['gnu']}.  Of these passing here: "
               f"{totals['both']}.")
    return summary, '\n'.join(lines) + '\n'


def main():
    p = argparse.ArgumentParser(description=__doc__,
                                formatter_class=argparse.RawDescriptionHelpFormatter)
    p.add_argument('names', nargs='*', default=[],
                   help='files or directories relative to test/ (not recursive)')
    p.add_argument('--test-dir', type=Path, default=Path('/opt/emacs-test/test'))
    p.add_argument('--out', type=Path, default=Path('/tmp/gnutest'))
    p.add_argument('--side', choices=('gnu', 'runtime', 'both', 'none'), default='both')
    p.add_argument('--emacs', default='emacs')
    p.add_argument('--binary', type=Path, default=ROOT / 'target' / 'nelisp-dynamic')
    p.add_argument('--dump', type=Path, default=ROOT / 'build' / 'nemacs-runtime.dump')
    p.add_argument('--jobs', type=int, default=4)
    p.add_argument('--timeout', type=float, default=180, help='runtime, per process')
    p.add_argument('--gnu-timeout', type=float, default=120)
    p.add_argument('--table', type=Path, help='write the Markdown table here')
    args = p.parse_args()
    args.test_dir = args.test_dir.resolve()
    args.out = args.out.resolve()
    args.binary = args.binary.resolve()
    args.dump = args.dump.resolve()
    files = part_files(args.test_dir, args.names)
    if not files:
        p.error('no test files selected')
    sides = {'both': ('gnu', 'runtime'), 'none': ()}.get(args.side, (args.side,))
    for side in sides:
        (args.out / side).mkdir(parents=True, exist_ok=True)
        with concurrent.futures.ThreadPoolExecutor(args.jobs) as pool:
            jobs = {pool.submit(run_file, side, rel, args): rel for rel in files}
            for job in concurrent.futures.as_completed(jobs):
                r = job.result()
                path_for(args.out, side, r['file']).write_text(json.dumps(r, indent=1))
                c = counts(r)
                print(f"{side} {r['file']}: tests={len(r['tests'])} pass={c['P']} "
                      f"fail={c['F'] + c['U']} skip={c['K']} {problem_text(r)} "
                      f"{r['seconds']}s", flush=True)
    summary, text = table(files, args)
    print(summary)
    if args.table:
        args.table.parent.mkdir(parents=True, exist_ok=True)
        args.table.write_text(f'{summary}\n\n{text}')


if __name__ == '__main__':
    main()
