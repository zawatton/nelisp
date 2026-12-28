#!/usr/bin/env python3
"""Run GNU Emacs's own test files on GNU batch and on the NeLisp runtime.

  tools/ai/gnu-test-run.py [options] PATH...

PATH is a directory or file below <tests>/lisp, for example `net' or
`lisp/org/org-tests'.  Each file runs in its own process (as GNU's
test/Makefile does: -L test/, `make check' selector, HOME=/nonexistent,
EMACS_TEST_DIRECTORY, LANG=C), at most -j at once, with GNU's ert.el on
both sides.  A test that crashes or hangs its process is recorded, and the
file is restarted without the tests already reported.  All processes run in
a private network namespace with only the loopback interface.

Results are kept per file and side under --out as JSON; --table renders
every record found there, so single files can be re-run.
"""
import argparse
import concurrent.futures
import fcntl
import json
import os
from pathlib import Path
import select
import shutil
import signal
import socket
import struct
import subprocess
import sys
import time

ROOT = Path(__file__).resolve().parents[2]
RUNNER = ROOT / 'tools/ai/gnu-test-run.el'
STATUSES = ('passed', 'failed', 'skipped', 'xfail')
MAX_RESTARTS = 25


def isolate_network():
    """Re-exec inside a namespace whose only interface is loopback."""
    if os.environ.get('GTR_NETNS') != '1':
        if shutil.which('unshare') and subprocess.run(['unshare', '-n', 'true'],
                                                       capture_output=True).returncode == 0:
            os.environ['GTR_NETNS'] = '1'
            os.execvp('unshare', ['unshare', '-n', sys.executable, *sys.argv])
        return
    with socket.socket(socket.AF_INET, socket.SOCK_DGRAM) as s:
        SIOCSIFFLAGS, IFF_UP = 0x8914, 0x1
        fcntl.ioctl(s, SIOCSIFFLAGS, struct.pack('16sH14x', b'lo', IFF_UP))


def test_files(tests, paths):
    found = []
    for p in paths:
        base = tests / p if p.startswith('lisp/') else tests / 'lisp' / p
        if base.is_dir():
            found += [f for f in sorted(base.rglob('*.el'))
                      if not any(part.endswith('resources') or part in ('manual', 'data', 'infra')
                                 for part in f.relative_to(tests).parts[:-1])
                      and not f.name.startswith('.')]
        else:
            f = base if base.suffix == '.el' else base.with_suffix('.el')
            if not f.is_file():
                sys.exit(f'gnu-test-run: no test file {f}')
            found.append(f)
    return found


def command(side, a):
    form = f'(progn (load {json.dumps(str(RUNNER))} nil t) (gtr-run) (kill-emacs 0))'
    if side == 'gnu':
        return [a.gnu, '--no-init-file', '--no-site-file', '--no-site-lisp', '--batch', '--eval', form]
    reloads = ''.join(f'(load {json.dumps(str(Path(f).resolve()))} nil t t)' for f in a.load_source)
    # The runtime entry evaluates without running startup; GNU batch has
    # already set these (package.el needs after-init-time).
    started = '(setq before-init-time (current-time) after-init-time (current-time))'
    form = f'(progn (nemacs-runtime-dump-reinit) {started} {reloads} {form[7:]}'
    return [str(a.binary), '--cold-load-from', str(a.dump), '--eval', form]


def run_once(argv, env, cwd, errpath, file_timeout, idle_timeout, state):
    """Run ARGV and fold its protocol lines into STATE; return how it ended."""
    with open(errpath, 'wb') as err:
        proc = subprocess.Popen(argv, cwd=cwd, env=env, stdin=subprocess.DEVNULL,
                                stdout=subprocess.PIPE, stderr=err, start_new_session=True)
    deadline = time.monotonic() + file_timeout
    last = time.monotonic()
    pending, end = b'', None
    out = open(str(errpath)[:-4] + '.out', 'wb')
    try:
        while True:
            now = time.monotonic()
            limit = min(deadline, last + idle_timeout)
            if now >= limit:
                end = 'timeout'
                break
            ready, _, _ = select.select([proc.stdout], [], [], min(1.0, limit - now))
            if not ready:
                if proc.poll() is not None:
                    break
                continue
            chunk = os.read(proc.stdout.fileno(), 65536)
            if not chunk:
                break
            out.write(chunk)
            pending += chunk
            *lines, pending = pending.split(b'\n')
            for raw in lines:
                if not raw.startswith(b'GT|'):
                    continue
                # Only protocol lines count as progress: a looping test that
                # keeps printing must still time out.
                last = time.monotonic()
                f = raw.decode('utf-8', 'replace').split('|', 2)
                kind = f[1]
                if kind == 'LOADED':
                    state['tests'] = max(state['tests'], int(f[2]))
                    state['loaded'] = True
                elif kind == 'LOAD-ERROR':
                    state['load_error'] = state['load_error'] or f[2]
                elif kind == 'START':
                    state['running'] = f[2]
                elif kind == 'R':
                    status, name = f[2].split('|', 1)
                    state['results'][name] = status
                    state['running'] = None
                elif kind == 'WHY':
                    name, why = f[2].split('|', 1)
                    state['why'][name] = why
                elif kind == 'DONE':
                    state['done'] = True
        if end is None:
            try:
                rc = proc.wait(timeout=10)
                end = f'exit {rc}'
            except subprocess.TimeoutExpired:
                end = 'timeout'
    finally:
        out.close()
        try:
            os.killpg(proc.pid, signal.SIGKILL)
        except ProcessLookupError:
            pass
        proc.wait()
    return end


def run_file(side, path, a):
    name = str(path.relative_to(a.tests).with_suffix(''))
    work = a.out / 'work' / side / name.replace('/', '__')
    shutil.rmtree(work, ignore_errors=True)
    (work / 'tmp').mkdir(parents=True)
    env = {k: v for k, v in os.environ.items()
           if not k.lower().endswith('_proxy') and not k.startswith('LC_')}
    env.update(LANG=a.lang, HOME='/nonexistent', TMPDIR=str(work / 'tmp'),
               EMACS_TEST_DIRECTORY=str(a.tests), GTR_FILE=str(path),
               GTR_SKIP=str(work / 'skip'))
    if side == 'nelisp':
        env.update(LC_ALL='C.UTF-8', NELISP_HOME=str(ROOT),
                   NELISP_GNU_LISP=str(ROOT / 'vendor/emacs-lisp'),
                   GTR_GNU_LISP=str(a.gnu_lisp))
    state = {'tests': 0, 'loaded': False, 'load_error': None, 'results': {},
             'why': {}, 'running': None, 'done': False}
    idle = a.idle_timeout * (1 if side == 'gnu' else a.scale)
    total = a.file_timeout * (1 if side == 'gnu' else a.scale)
    started = time.monotonic()
    problem, restarts = None, 0
    while True:
        (work / 'skip').write_text(''.join(n + '\n' for n in state['results']))
        state['running'], state['done'] = None, False
        left = total - (time.monotonic() - started)
        end = run_once(command(side, a), env, work, work / f'run{restarts}.err', max(left, 1), idle, state)
        if state['done']:
            break
        kind = 'timeout' if end == 'timeout' else f'crash ({end})'
        if state['running'] is None:
            problem = problem or (f'{kind} while loading' if not state['loaded']
                                  else f'{kind} between tests')
            break
        state['results'][state['running']] = 'timeout' if end == 'timeout' else 'crash'
        problem = problem or kind
        restarts += 1
        if restarts > MAX_RESTARTS or time.monotonic() - started >= total:
            problem += ', gave up'
            break
    rec = {'file': name, 'side': side, 'tests': max(state['tests'], len(state['results'])),
           'results': state['results'], 'why': state['why'], 'load_error': state['load_error'],
           'problem': problem, 'seconds': round(time.monotonic() - started, 1)}
    dest = a.out / 'results' / side
    dest.mkdir(parents=True, exist_ok=True)
    (dest / (name.replace('/', '__') + '.json')).write_text(json.dumps(rec, indent=1, sort_keys=True) + '\n')
    shutil.rmtree(work / 'tmp', ignore_errors=True)
    return rec


def count(rec, status):
    return sum(1 for s in rec['results'].values() if s == status) if rec else 0


def both_passed(g, n):
    if not g or not n:
        return 0
    return sum(1 for t, s in g['results'].items() if s == 'passed' and n['results'].get(t) == 'passed')


def note(rec):
    if rec is None:
        return 'not run'
    if rec['problem']:
        return rec['problem']
    if rec['load_error']:
        return 'load error'
    return ''


def load_records(out):
    recs = {}
    for side in ('gnu', 'nelisp'):
        for f in sorted((out / 'results' / side).glob('*.json')):
            r = json.loads(f.read_text())
            recs.setdefault(r['file'], {})[side] = r
    return recs


def table(out):
    recs = load_records(out)
    head = ['file', 'GNU tests', 'pass', 'fail', 'skip', 'xfail', 'GNU crash/timeout',
            'NeLisp tests', 'pass', 'fail', 'skip', 'xfail', 'NeLisp crash/timeout', 'GNU pass, pass here']
    lines = ['| ' + ' | '.join(head) + ' |', '|' + '---|' * len(head)]
    totals = {'gnu': [0] * 5, 'nelisp': [0] * 5}
    both = 0
    for name in sorted(recs):
        row = [name]
        for side in ('gnu', 'nelisp'):
            r = recs[name].get(side)
            nums = [r['tests'] if r else 0] + [count(r, s) for s in STATUSES]
            totals[side] = [x + y for x, y in zip(totals[side], nums)]
            row += [str(x) for x in nums] + [note(r)]
        b = both_passed(recs[name].get('gnu'), recs[name].get('nelisp'))
        both += b
        lines.append('| ' + ' | '.join(row + [str(b)]) + ' |')
    total = ['total (%d files)' % len(recs)]
    for side in ('gnu', 'nelisp'):
        total += [str(x) for x in totals[side]] + ['']
    lines.append('| ' + ' | '.join(total + [str(both)]) + ' |')
    summary = f'Tests passing on GNU: {totals["gnu"][1]}; of these passing on NeLisp: {both}.'
    return summary, '\n'.join(lines) + '\n'


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument('paths', nargs='*')
    ap.add_argument('--tests', type=Path, default=Path('/opt/emacs-test/test'))
    ap.add_argument('--out', type=Path, default=ROOT / 'target/gnu-test')
    ap.add_argument('--gnu', default=os.environ.get('GNU_EMACS', 'emacs'))
    ap.add_argument('--gnu-lisp', type=Path, default=Path('/opt/emacs-src/lisp'),
                    help="GNU's lisp/ tree, the runtime's last resort for libraries vendor/ lacks")
    ap.add_argument('--binary', type=Path, default=ROOT / 'target/nelisp-dynamic')
    ap.add_argument('--dump', type=Path, default=ROOT / 'build/nemacs-runtime.dump')
    ap.add_argument('--side', choices=('gnu', 'nelisp', 'both'), default='both')
    ap.add_argument('-j', type=int, default=4)
    ap.add_argument('--lang', default='C')
    ap.add_argument('--idle-timeout', type=float, default=60, help='seconds without a finished test (GNU)')
    ap.add_argument('--file-timeout', type=float, default=300, help='seconds for one file (GNU)')
    ap.add_argument('--scale', type=float, default=2, help='time limit factor for NeLisp')
    ap.add_argument('--load-source', action='append', default=[],
                    help='load this file into the runtime before the test (development only)')
    ap.add_argument('--table', action='store_true', help='print the table of all recorded results')
    ap.add_argument('--write-table', type=Path, help='write the table into this Markdown file')
    a = ap.parse_args()
    a.tests, a.out = a.tests.resolve(), a.out.resolve()
    a.binary, a.dump = a.binary.resolve(), a.dump.resolve()
    if a.paths:
        isolate_network()
        sides = ('gnu', 'nelisp') if a.side == 'both' else (a.side,)
        jobs = [(s, f) for f in test_files(a.tests, a.paths) for s in sides]
        with concurrent.futures.ThreadPoolExecutor(max_workers=min(a.j, 4)) as pool:
            futures = {pool.submit(run_file, s, f, a): (s, f) for s, f in jobs}
            for done in concurrent.futures.as_completed(futures):
                r = done.result()
                print(f'{r["side"]:6} {r["file"]}: tests={r["tests"]} '
                      + ' '.join(f'{s}={count(r, s)}' for s in STATUSES)
                      + (f' [{note(r)}]' if note(r) else '') + f' {r["seconds"]}s', flush=True)
    if a.write_table:
        summary, text = table(a.out)
        old = a.write_table.read_text() if a.write_table.exists() else ''
        head = old.split('<!-- table -->')[0] if '<!-- table -->' in old else '# GNU tests\n\n'
        a.write_table.parent.mkdir(parents=True, exist_ok=True)
        a.write_table.write_text(head + '<!-- table -->\n\n' + summary + '\n\n' + text)
        print(summary)
    elif a.table:
        print(*table(a.out), sep='\n\n')


if __name__ == '__main__':
    main()
