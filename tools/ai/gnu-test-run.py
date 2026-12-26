#!/usr/bin/env python3
"""Run GNU Emacs's own ERT files on GNU batch Emacs and on the runtime, and compare.

One process per test file (GNU's test/Makefile: `-l ert -l FILE.el
--eval (ert-run-tests-batch-and-exit SELECTOR)', LANG=C, HOME=/nonexistent,
EMACS_TEST_DIRECTORY = the test tree, so `ert-resource-file' finds GNU's
resources).  Both sides load the same FILE.el and GNU's genuine ert.el.

A process that dies or exceeds the time limit loses only the test it was in:
that test is recorded as `crash' or `timeout' and a new process continues with
the tests after it.  A test counts only if it passes on GNU here.

  tools/ai/gnu-test-run.py --tests src                      # a directory
  tools/ai/gnu-test-run.py --tests src/fns-tests.el --only runtime --failures
  tools/ai/gnu-test-run.py --tests src --table docs/gnu-tests/part.md

Results are kept in OUT/{gnu,runtime}/NAME.{json,log}.  `--only SIDE' runs one
side and takes the other from there.
"""
import argparse
import collections
import concurrent.futures
import json
import os
from pathlib import Path
import re
import resource
import shutil
import signal
import subprocess
import sys
import time

ap = argparse.ArgumentParser(description=__doc__,
                             formatter_class=argparse.RawDescriptionHelpFormatter)
ap.add_argument('--tests', action='append', required=True,
                help='file or directory below --test-root (repeatable)')
ap.add_argument('--test-root', type=Path, default=Path('/opt/emacs-test'))
ap.add_argument('--root', type=Path, default=Path(__file__).resolve().parents[2])
ap.add_argument('--binary', type=Path, help='default ROOT/target/nelisp')
ap.add_argument('--dump', type=Path, help='default ROOT/build/nemacs-runtime.dump')
ap.add_argument('--emacs', default='emacs')
ap.add_argument('--only', choices=('gnu', 'runtime'))
ap.add_argument('--out', type=Path, default=Path('/tmp/gnu-test'))
ap.add_argument('--timeout', type=int, default=60,
                help='seconds without a finished test before a process is stopped')
ap.add_argument('--jobs', type=int, default=4)
ap.add_argument('--select', help='ERT selector; default as `make check\'')
ap.add_argument('--load-source', action='append', default=[], type=Path,
                help='runtime only: load this file first (development)')
ap.add_argument('--table', type=Path, help='write the Markdown table here')
ap.add_argument('--title', default='GNU Emacs test suite on the runtime')
ap.add_argument('--failures', action='store_true',
                help='print each counted test that does not pass, with its condition')
a = ap.parse_args()

ROOT = a.root.resolve()
TESTS = a.test_root.resolve()
OUT = a.out.resolve()
BINARY = (a.binary or ROOT / 'target/nelisp').resolve()
DUMP = (a.dump or ROOT / 'build/nemacs-runtime.dump').resolve()
SELECT = a.select or '(not (or (tag :expensive-test) (tag :unstable) (tag :nativecomp)))'
MAX_RESTARTS = 40
RESULT = re.compile(r'^ *(passed|PASSED|failed|FAILED|skipped|quit|QUIT|aborted|ABORTED|BLOCKED)'
                    r' +(\d+)/(\d+)  (.+?) \(\d+\.\d+ sec\)', re.M)
LISTED = re.compile(r'^GNUTEST-LIST (.*)$', re.M)


def lisp(s):
    return '"' + str(s).replace('\\', '\\\\').replace('"', '\\"') + '"'


def files():
    found = []
    for t in a.tests:
        p = TESTS / t
        if p.is_dir():
            for f in sorted(p.rglob('*.el')):
                parts = f.relative_to(TESTS).parts[:-1]
                if any(x in ('manual', 'data', 'infra') or x.endswith('resources') for x in parts):
                    continue
                if not f.name.startswith('.'):
                    found.append(f)
        elif p.is_file():
            found.append(p)
        else:
            ap.error(f'no such test: {p}')
    return list(dict.fromkeys(found))


def command(side, test, selector):
    run = (f'(progn (message "GNUTEST-LIST %s" (mapconcat (lambda (x) (format "%S" (ert-test-name x)))'
           f' (ert-select-tests (quote {selector}) t) " "))'
           f' (ert-run-tests-batch-and-exit (quote {selector})))')
    if side == 'gnu':
        return [a.emacs, '--batch', '--no-init-file', '--no-site-file', '--no-site-lisp',
                '-L', f':{TESTS}', '-l', 'ert', '-l', str(test), '--eval', run]
    loads = ' '.join(f'(load {lisp(p.resolve())} nil t t)' for p in a.load_source)
    form = (f'(progn (nemacs-runtime-dump-reinit) {loads}'
            f' (setq load-path (append load-path (list {lisp(TESTS)})))'
            f' (load "ert" nil t) (load {lisp(test)} nil t) {run})')
    return [str(BINARY), '--cold-load-from', str(DUMP), '--eval', form]


def limits():
    resource.setrlimit(resource.RLIMIT_AS, (8 << 30, 8 << 30))


def run_once(side, test, selector, log, work):
    """Run one process; return (exit status or 'timeout', its output)."""
    for d in ('tmp', 'cwd'):
        shutil.rmtree(work / d, ignore_errors=True)
        (work / d).mkdir(parents=True)
    env = {k: v for k, v in os.environ.items()
           if k not in ('EMACSDATA', 'EMACSDOC', 'EMACSLOADPATH', 'EMACSPATH', 'GREP_OPTIONS',
                        'XDG_CONFIG_HOME', 'EMACS', 'INSIDE_EMACS')}
    env.update(LANG='C', LC_ALL='C.UTF-8', HOME='/nonexistent', TMPDIR=str(work / 'tmp'),
               EMACS_TEST_DIRECTORY=str(TESTS))
    if side == 'runtime':
        env.update(NELISP_HOME=str(ROOT), NELISP_GNU_LISP=str(ROOT / 'vendor/emacs-lisp'))
    with log.open('ab') as f:
        start = f.tell()
        p = subprocess.Popen(command(side, test, selector), cwd=test.parent, env=env,
                             stdin=subprocess.DEVNULL, stdout=f, stderr=subprocess.STDOUT,
                             start_new_session=True, preexec_fn=limits)
        done, last, status = 0, time.monotonic(), None
        while status is None:
            try:
                status = p.wait(0.2)
            except subprocess.TimeoutExpired:
                n = len(RESULT.findall(log.read_bytes()[start:].decode('utf-8', 'replace')))
                if n != done:
                    done, last = n, time.monotonic()
                elif time.monotonic() - last > a.timeout:
                    status = 'timeout'
        try:                    # the whole process group, also children left behind
            os.killpg(p.pid, signal.SIGKILL)
        except ProcessLookupError:
            pass
        p.wait()
    return status, log.read_bytes()[start:].decode('utf-8', 'replace')


def run_file(side, test):
    name = str(test.relative_to(TESTS))[:-3].replace('/', '__')
    d = OUT / side
    d.mkdir(parents=True, exist_ok=True)
    log = d / (name + '.log')
    log.unlink(missing_ok=True)
    work = d / 'work' / name
    result, order, note, selector, started = {}, None, '', SELECT, time.monotonic()
    for _ in range(MAX_RESTARTS):
        status, text = run_once(side, test, selector, log, work)
        listed = LISTED.search(text)
        if not listed:
            if order is None:
                lines = [x for x in text.splitlines() if x.strip()]
                note = 'timeout while loading' if status == 'timeout' else f'does not load (exit {status})'
                note += ': ' + (lines[-1][:200] if lines else '')
            break
        names = listed.group(1).split(' ') if listed.group(1) else []
        if order is None:
            order = names
        for word, _i, _n, test_name in RESULT.findall(text):
            result[test_name] = {'passed': 'pass', 'PASSED': 'unexpected pass', 'failed': 'xfail',
                                 'skipped': 'skip'}.get(word, 'fail')
        left = [x for x in names if x not in result]
        if not left:
            break
        result[left[0]] = 'timeout' if status == 'timeout' else f'crash {status}'
        if len(left) == 1:
            break
        selector = '(member ' + ' '.join(left[1:]) + ')'
    shutil.rmtree(work, ignore_errors=True)
    record = {'file': str(test.relative_to(TESTS)), 'note': note, 'order': order or [],
              'result': result, 'seconds': round(time.monotonic() - started, 1)}
    (d / (name + '.json')).write_text(json.dumps(record, indent=1) + '\n')
    return record


def stored(side, test):
    p = OUT / side / (str(test.relative_to(TESTS))[:-3].replace('/', '__') + '.json')
    return json.loads(p.read_text()) if p.exists() else None


def count(rec):
    c = collections.Counter(v.split()[0] for v in rec['result'].values())
    ended = ' '.join(f'{c[k]} {k}' for k in ('crash', 'timeout') if c[k])
    if rec['note']:
        ended = rec['note'].split(':')[0]
    return [len(rec['order']), c['pass'], c['fail'] + c['unexpected'], c['skip'], c['xfail'], ended or '-']


def condition(side, test, name):
    """The condition ERT printed for test NAME."""
    log = OUT / side / (str(test.relative_to(TESTS))[:-3].replace('/', '__') + '.log')
    m = re.search(r'^Test ' + re.escape(name) + r' condition:\n(.*?)\n *(?:FAILED|failed|skipped|ABORTED|QUIT) ',
                  log.read_text(errors='replace'), re.M | re.S)
    return ' '.join(m.group(1).split())[:400] if m else ''


todo = files()
sides = [a.only] if a.only else ['gnu', 'runtime']
with concurrent.futures.ThreadPoolExecutor(a.jobs) as pool:
    # Longest first (by the last stored run), so that the slow files do not trail.
    pairs = sorted(((s, f) for s in sides for f in todo),
                   key=lambda x: -(stored(*x) or {}).get('seconds', 0))
    jobs = {pool.submit(run_file, s, f): (s, f) for s, f in pairs}
    for j in concurrent.futures.as_completed(jobs):
        s, f = jobs[j]
        r = j.result()
        print(f'{s:8}{r["file"]:36}', *count(r), f'{r["seconds"]}s', flush=True)

head = ('tests', 'pass', 'fail', 'skip', 'xfail', 'crash/timeout')
rows, total, missing = [], [0] * 12, []
for f in todo:
    g, r = stored('gnu', f), stored('runtime', f)
    if not (g and r):
        print('no stored result for both sides:', f.relative_to(TESTS), file=sys.stderr)
        continue
    cg, cr = count(g), count(r)
    good = [n for n in g['order'] if g['result'].get(n) == 'pass']
    here = [n for n in good if r['result'].get(n) == 'pass']
    rows.append([g['file'], *cg, *cr, len(good), len(here)])
    for i, v in enumerate(cg[:5] + cr[:5] + [len(good), len(here)]):
        total[i] += v
    missing += [(f, n, r['result'].get(n, 'not run' if not r['note'] else 'file not loaded'))
                for n in good if n not in here]
if a.failures:
    for f, n, why in missing:
        print(f'{f.relative_to(TESTS)}\t{n}\t{why}\t{condition("runtime", f, n)}')
    for f in todo:
        r = stored('runtime', f)
        if r and r['note']:
            print(f'{r["file"]}\tNOTE\t{r["note"]}')
print(f'TOTAL counted (pass on GNU)={total[10]} pass here={total[11]}')
if a.table:
    cols = ['file'] + ['GNU ' + h for h in head] + ['here ' + h for h in head] + ['counted', 'counted passing here']
    lines = [f'# {a.title}', '',
             'Written by `tools/ai/gnu-test-run.py`. "counted": tests that pass on GNU batch here.', '',
             f'**Counted {total[10]}, of these passing here {total[11]}.**', '',
             '| ' + ' | '.join(cols) + ' |', '|' + '---|' * len(cols)]
    lines += ['| ' + ' | '.join(map(str, r)) + ' |' for r in rows]
    t = total
    lines += ['| ' + ' | '.join(map(str, ['**total**', *t[:5], '', *t[5:10], '', t[10], t[11]])) + ' |', '']
    if missing:
        lines += ['## Counted tests that do not pass here', '']
        lines += [f'- `{f.relative_to(TESTS)}` `{n}`: {why}' for f, n, why in missing] + ['']
    a.table.parent.mkdir(parents=True, exist_ok=True)
    a.table.write_text('\n'.join(lines))
