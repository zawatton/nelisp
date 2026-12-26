#!/usr/bin/env python3
"""Run GNU Emacs 31.1's own ERT files on GNU batch and on the NeLisp runtime.

One process per test file and side, at most --jobs at once.  The command line
follows GNU's test/Makefile.in: --no-init-file --no-site-file --no-site-lisp,
-L :TESTDIR, LANG=C, HOME=/nonexistent, EMACS_TEST_DIRECTORY, GNU's ert.el,
the default selector (no expensive, unstable or native-comp tests) and the
test source (.el) loaded, so `ert-resource-directory' finds the resources.

A process that dies or makes no progress is restarted with the tests already
reported skipped; the test it was running is recorded as crash or timeout.
A test counts only when GNU batch passes it here.

Usage:
  gnu-test-run.py --test-root /opt/emacs-test/test --out DIR \
      [--binary target/nelisp] [--dump build/nemacs-runtime.dump] \
      [--side gnu,nelisp] [--jobs 4] [--md docs/gnu-tests/X.md] PATH...
PATH is relative to --test-root: a test file or a directory of them.
"""
import argparse
import concurrent.futures
import json
import os
import resource
import shutil
import signal
import subprocess
import sys
import tempfile
import time
from pathlib import Path

DRIVER = r''';;; -*- lexical-binding: t -*-
(require 'ert)
(defvar gtr--names nil)
(defun gtr--emit (&rest parts)
  (princ (concat "\nGTR|" (mapconcat #'identity parts "|") "\n") t))
(defun gtr--short (object)
  (let* ((print-length 12) (print-level 6)
         (s (condition-case nil (prin1-to-string object) (error "<unprintable>"))))
    (setq s (replace-regexp-in-string "[\n\r|]" " " s))
    (if (> (length s) 400) (substring s 0 400) s)))
(defun gtr--status (test result)
  (cond ((ert-test-skipped-p result) "skipped")
        ((ert-test-result-expected-p test result)
         (if (ert-test-passed-p result) "passed" "xfail"))
        ((ert-test-passed-p result) "upass")
        (t "failed")))
(defun gtr--listener (event &rest args)
  (cond ((eq event 'test-started)
         (gtr--emit "START" (symbol-name (ert-test-name (nth 1 args)))))
        ((eq event 'test-ended)
         (let ((test (nth 1 args)) (result (nth 2 args)))
           (gtr--emit "R" (symbol-name (ert-test-name test))
                      (gtr--status test result)
                      (if (ert-test-result-with-condition-p result)
                          (gtr--short (ert-test-result-with-condition-condition result))
                        ""))))))
(defun gtr-run ()
  (let ((file (getenv "GTR_FILE"))
        (orig (symbol-function 'ert-set-test))
        (done (let ((f (getenv "GTR_SKIP")))
                (and f (file-readable-p f)
                     (with-temp-buffer
                       (insert-file-contents f)
                       (mapcar #'intern (split-string (buffer-string) "\n" t))))))
        selected)
    (fset 'ert-set-test
          (lambda (name definition)
            (unless (memq name gtr--names) (push name gtr--names))
            (funcall orig name definition)))
    (condition-case err
        (load file nil t)
      (error (gtr--emit "LOAD-ERROR" (gtr--short err))))
    (fset 'ert-set-test orig)
    (let ((selector '(not (or (tag :expensive-test) (tag :unstable) (tag :nativecomp)))))
      (dolist (name (reverse gtr--names))
        (when (ert-select-tests selector (list (ert-get-test name)))
          (gtr--emit "TEST" (symbol-name name))
          (unless (memq name done) (push name selected)))))
    (gtr--emit "LOADED")
    (when selected
      (ert-run-tests (cons 'member (nreverse selected)) #'gtr--listener))
    (gtr--emit "DONE")
    (kill-emacs 0)))
'''

MAX_RESTARTS = 25


def kill_group(proc):
    try:
        os.killpg(proc.pid, signal.SIGKILL)
    except ProcessLookupError:
        pass


def limits():
    gib = 8 * 1024 ** 3
    resource.setrlimit(resource.RLIMIT_AS, (gib, gib))
    resource.setrlimit(resource.RLIMIT_CORE, (0, 0))


def command(a, side, driver, testdir):
    path_form = f'(setq load-path (append load-path (list {json.dumps(testdir)})))'
    body = f'{path_form} (load {json.dumps(str(driver))} nil t) (gtr-run)'
    if side == 'gnu':
        return [a.emacs, '--batch', '--no-init-file', '--no-site-file',
                '--no-site-lisp', '--eval', f'(progn {body})']
    # GNU batch evaluates after startup finished, which this entry skips.
    started = '(setq before-init-time (current-time) after-init-time (current-time))'
    return [str(a.binary), '--cold-load-from', str(a.dump), '--eval',
            f'(progn (nemacs-runtime-dump-reinit) {started} {body})']


def run_once(a, side, src, driver, work, skip, attempt):
    """Run one process; return (lines, returncode or 'timeout', stderr tail)."""
    tmp = work / f'tmp{attempt}'
    tmp.mkdir()
    skipfile = work / 'skip'
    skipfile.write_text(''.join(s + '\n' for s in skip))
    env = {k: v for k, v in os.environ.items()
           if k not in ('LC_ALL', 'EMACSDATA', 'EMACSDOC', 'EMACSLOADPATH',
                        'EMACSPATH', 'GREP_OPTIONS', 'XDG_CONFIG_HOME', 'EMACS')}
    env.update(LANG='C', HOME='/nonexistent', TMPDIR=str(tmp), TZ='UTC',
               EMACS_TEST_DIRECTORY=str(a.test_root), GTR_FILE=str(src),
               GTR_SKIP=str(skipfile))
    if side == 'nelisp':
        env['NELISP_HOME'] = str(a.root)
    out, err = work / f'out{attempt}', work / f'err{attempt}'
    with out.open('wb') as o, err.open('wb') as e:
        proc = subprocess.Popen(command(a, side, driver, str(a.test_root)),
                                cwd=tmp, env=env, stdin=subprocess.DEVNULL,
                                stdout=o, stderr=e, start_new_session=True,
                                preexec_fn=limits)
        start = last = time.monotonic()
        seen, rc = 0, None
        with out.open('rb') as reader:
            while rc is None:
                try:
                    rc = proc.wait(timeout=0.2)
                except subprocess.TimeoutExpired:
                    pass
                chunk = reader.read()
                now = time.monotonic()
                n = chunk.count(b'GTR|')
                if n:
                    seen, last = seen + n, now
                size = os.fstat(reader.fileno()).st_size
                if rc is None and (now - last > a.test_timeout
                                   or now - start > a.file_timeout
                                   or size > 50 * 1024 * 1024):
                    kill_group(proc)
                    proc.wait()
                    rc = 'timeout'
        kill_group(proc)
    lines = [l for l in out.read_bytes().decode('utf-8', 'replace').split('\n')
             if l.startswith('GTR|')]
    tail = err.read_bytes()[-1500:].decode('utf-8', 'replace')
    shutil.rmtree(tmp, ignore_errors=True)
    return lines, rc, tail


def run_file(a, side, rel, driver):
    src = a.test_root / rel
    work = Path(tempfile.mkdtemp(prefix='gtr-', dir=a.out / 'work'))
    tests, results, skip = [], {}, []
    rec = {'load_error': None, 'fatal': None, 'crashes': 0, 'timeouts': 0}
    began = time.monotonic()
    for attempt in range(MAX_RESTARTS + 1):
        lines, rc, tail = run_once(a, side, src, driver, work, skip, attempt)
        current, done, loaded = None, False, False
        for line in lines:
            f = line.split('|')
            if f[1] == 'TEST' and f[2] not in tests:
                tests.append(f[2])
            elif f[1] == 'LOAD-ERROR':
                rec['load_error'] = '|'.join(f[2:])
            elif f[1] == 'LOADED':
                loaded = True
            elif f[1] == 'START':
                current = f[2]
            elif f[1] == 'R' and len(f) >= 5:
                results[f[2]] = [f[3], '|'.join(f[4:])]
                skip.append(f[2])
                current = None
            elif f[1] == 'DONE':
                done = True
        if done:
            break
        kind = 'timeout' if rc == 'timeout' else 'crash'
        detail = f'rc={rc} {tail.strip()[-300:]}'
        if not loaded:
            rec['fatal'] = f'{kind} while loading: {detail}'
            break
        if current is None:
            rec['fatal'] = f'{kind} between tests: {detail}'
            break
        results[current] = [kind, detail]
        skip.append(current)
        rec['crashes' if kind == 'crash' else 'timeouts'] += 1
        if time.monotonic() - began > a.file_timeout * 2:
            rec['fatal'] = 'gave up: file time budget'
            break
    else:
        rec['fatal'] = 'gave up: too many restarts'
    shutil.rmtree(work, ignore_errors=True)
    rec.update(tests=tests, results=results,
               seconds=round(time.monotonic() - began, 1))
    return rec


def counts(rec):
    c = dict.fromkeys(('passed', 'failed', 'skipped', 'xfail', 'bad'), 0)
    for status, _ in rec['results'].values():
        if status in ('passed', 'skipped', 'xfail'):
            c[status] += 1
        elif status in ('failed', 'upass'):
            c['failed'] += 1
        else:
            c['bad'] += 1
    return c


def note(rec):
    parts = []
    if rec['crashes']:
        parts.append(f"{rec['crashes']} crash")
    if rec['timeouts']:
        parts.append(f"{rec['timeouts']} timeout")
    if rec['fatal']:
        parts.append(rec['fatal'].split(':')[0])
    if rec['load_error']:
        parts.append('load error')
    return ', '.join(parts) or '-'


def cells(rec):
    if rec is None:
        return ['-'] * 6
    c = counts(rec)
    return [str(len(rec['tests'])), str(c['passed']), str(c['failed']),
            str(c['skipped']), str(c['xfail']), note(rec)]


def totals(data):
    gnu_passed = here = 0
    for sides in data.values():
        g, n = sides.get('gnu'), sides.get('nelisp')
        if not g:
            continue
        ok = [t for t, r in g['results'].items() if r[0] == 'passed']
        gnu_passed += len(ok)
        if n:
            here += sum(1 for t in ok if n['results'].get(t, [''])[0] == 'passed')
    return gnu_passed, here


def write_md(path, data, title):
    gnu_passed, here = totals(data)
    lines = [f'# {title}', '',
             'Made by `tools/ai/gnu-test-run.py`: GNU Emacs 31.1 test files, one process',
             'per file, GNU `ert.el` on both sides.  Columns are tests, passed, failed,',
             'skipped, expected failures, and crash or timeout.  "ok" is the number of',
             'tests that pass on GNU batch here and also pass on the runtime.', '',
             f'**Tests passing on GNU: {gnu_passed}.  Of these, passing on the runtime: {here}.**', '',
             '| file | GNU tests | pass | fail | skip | xfail | crash/timeout |'
             ' NeLisp tests | pass | fail | skip | xfail | crash/timeout | ok |',
             '|' + '---|' * 14]
    for rel in sorted(data):
        g, n = data[rel].get('gnu'), data[rel].get('nelisp')
        ok = '-'
        if g and n:
            want = [t for t, r in g['results'].items() if r[0] == 'passed']
            ok = f"{sum(1 for t in want if n['results'].get(t, [''])[0] == 'passed')}/{len(want)}"
        lines.append('| ' + ' | '.join([rel] + cells(g) + cells(n) + [ok]) + ' |')
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text('\n'.join(lines) + '\n')


def main():
    root = Path(__file__).resolve().parents[2]
    p = argparse.ArgumentParser(description=__doc__,
                                formatter_class=argparse.RawDescriptionHelpFormatter)
    p.add_argument('paths', nargs='*')
    p.add_argument('--test-root', type=Path, default=Path('/opt/emacs-test/test'))
    p.add_argument('--root', type=Path, default=root)
    p.add_argument('--binary', type=Path, default=root / 'target/nelisp')
    p.add_argument('--dump', type=Path, default=root / 'build/nemacs-runtime.dump')
    p.add_argument('--emacs', default='emacs')
    p.add_argument('--side', default='gnu,nelisp')
    p.add_argument('--jobs', type=int, default=4)
    p.add_argument('--test-timeout', type=float, default=60,
                   help='seconds without a result before the process is killed')
    p.add_argument('--file-timeout', type=float, default=600)
    p.add_argument('--out', type=Path, required=True,
                   help='results.json is merged here; reruns replace entries')
    p.add_argument('--md', type=Path, help='write the table here')
    p.add_argument('--title', default='GNU Emacs tests on the runtime')
    a = p.parse_args()
    for name in ('test_root', 'root', 'binary', 'dump', 'out'):
        setattr(a, name, getattr(a, name).resolve())
    (a.out / 'work').mkdir(parents=True, exist_ok=True)
    driver = a.out / 'driver.el'
    driver.write_text(DRIVER)
    store = a.out / 'results.json'
    data = json.loads(store.read_text()) if store.exists() else {}
    files = []
    for arg in a.paths:
        path = a.test_root / arg
        found = sorted(path.rglob('*-tests.el')) if path.is_dir() else [path]
        for f in found:
            rel = f.relative_to(a.test_root).as_posix()
            if not f.is_file():
                p.error(f'no such test file: {f}')
            if not any(part.endswith('-resources') for part in f.parts):
                files.append(rel)
    jobs = [(side, rel) for rel in files for side in a.side.split(',')]
    with concurrent.futures.ThreadPoolExecutor(a.jobs) as pool:
        futures = {pool.submit(run_file, a, side, rel, driver): (side, rel)
                   for side, rel in jobs}
        for fut in concurrent.futures.as_completed(futures):
            side, rel = futures[fut]
            rec = fut.result()
            data.setdefault(rel, {})[side] = rec
            print(f'{side:6} {rel}: {" ".join(cells(rec))} {rec["seconds"]}s', flush=True)
            store.write_text(json.dumps(data, indent=1, sort_keys=True) + '\n')
    if a.md:
        write_md(a.md, data, a.title)
    gnu_passed, here = totals(data)
    print(f'GNU_PASS={gnu_passed} NELISP_OK={here}')


if __name__ == '__main__':
    sys.exit(main())
