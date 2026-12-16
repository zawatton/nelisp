#!/usr/bin/env python3
"""PAGEMAP_SCAN provider acceptance, real bounded standalone subprocesses.

No C/ctypes. Generated stores and clone trampoline use the existing signal
suite's helpers. Evidence stays in .lane-tmp; --case avoids unrelated launches.
--negative-control suppresses scan output and MUST make the raw row fail.
"""
import argparse
import hashlib
import importlib.util
import json
import os
from pathlib import Path
import subprocess
import tempfile
import time

ROOT = Path(__file__).resolve().parents[1]
spec = importlib.util.spec_from_file_location("signal_tests", ROOT / "test/nelisp-write-tracker-test.py")
sig = importlib.util.module_from_spec(spec)
spec.loader.exec_module(sig)

COMMON = r'''
(nemacs-runtime-dump-reinit)
(add-to-list 'load-path (expand-file-name "lisp"))
(require 'nelisp-pagemap-scan)
(load HELPERS nil t t)
(defun signal-test-assert (ok) (unless ok (error "pagemap assertion failed")))
(defun signal-test-code (bytes)
 (let ((code (syscall-direct 9 0 4096 3 34 -1 0)) (i 0))
  (dolist (byte bytes) (ptr-write-u8 code i byte) (setq i (1+ i)))
  (signal-test-assert (= (syscall-direct 10 code 4096 5 0 0 0) 0)) code))
(defun dirty-set ()
 (let ((i (nelisp-dirty-pages-find-next-set provider 0)) (result nil))
  (while i (push i result) (setq i (nelisp-dirty-pages-find-next-set provider (1+ i))))
  (nreverse result)))
(setq p (syscall-direct 9 0 (* 1200 4096) 3 34 -1 0))
(signal-test-assert (> p 4096))
(signal-test-assert (= (syscall-direct 28 p (* 1200 4096) 15 0 0 0) 0))
;; Include populated and unpopulated pages in every row.
(ptr-write-u64 p 0 99)
PRE_OPEN
(setq provider (nelisp-dirty-pages-open PROVIDER p (* 1200 4096)))
(signal-test-assert (eq (plist-get provider :provider) EXPECT_PROVIDER))
(signal-test-assert (eq (nelisp-dirty-pages-epoch-begin provider) EXPECT_MODE))
'''

CASES = {
    "raw": r'''
(ptr-write-u64 p 4096 123)
(nelisp-dirty-pages-epoch-end provider)
(signal-test-assert (equal (dirty-set) '(1)))
(signal-test-assert (= (ptr-read-u64 p 4096) 123))
''',
    "compiled": r'''
(setq store (signal-test-code signal-test-store))
(ptr-call store (+ p (* 63 4096)) 321 0 0 0 0)
(ptr-call store (+ p (* 64 4096)) 654 0 0 0 0)
(nelisp-dirty-pages-epoch-end provider)
(signal-test-assert (equal (dirty-set) '(63 64)))
(signal-test-assert (= (ptr-read-u64 p (* 64 4096)) 654))
''',
    "bulk": r'''
(ptr-write-bytes (+ p 4088) "abcdefghijklmnopqrstuvwxyz012345")
(nelisp-dirty-pages-epoch-end provider)
(signal-test-assert (equal (dirty-set) '(0 1)))
(signal-test-assert (equal (ptr-read-bytes (+ p 4088) 32) "abcdefghijklmnopqrstuvwxyz012345"))
''',
    "kernel": r'''
;; Direct read(2), no writer-unprotect wrapper and no user-mode repair store.
(setq arg (alloc-bytes 32 8)) (ptr-write-bytes arg "/dev/zero\0")
(setq fd (syscall-direct 2 arg 0 0 0 0 0)) (signal-test-assert (>= fd 0))
(signal-test-assert (= (syscall-direct 0 fd (+ p 4094) 8 0 0 0) 8))
(syscall-direct 3 fd 0 0 0 0 0)
(nelisp-dirty-pages-epoch-end provider)
(signal-test-assert (equal (dirty-set) '(0 1)))
(signal-test-assert (= (ptr-read-u64 (+ p 4094) 0) 0))
''',
    "epochs": r'''
(ptr-write-u64 p 0 123)
(nelisp-dirty-pages-mark-dirty provider (+ p (* 64 4096)) 1)
(nelisp-dirty-pages-epoch-end provider)
(signal-test-assert (equal (dirty-set) '(0 64)))
;; A collector write after atomic end must survive the next begin.
(ptr-write-u64 p (* 3 4096) 456)
(nelisp-dirty-pages-epoch-begin provider)
(ptr-write-u64 p 0 789)
(nelisp-dirty-pages-epoch-end provider)
(signal-test-assert (equal (dirty-set) '(0 3)))
(nelisp-dirty-pages-epoch-begin provider)
(nelisp-dirty-pages-epoch-end provider)
(signal-test-assert (not (dirty-set)))
''',
    "pagination": r'''
(setq scatter (signal-test-code signal-test-scatter))
(ptr-call scatter p 600 0 0 0 0)
(setq real-sys (symbol-function 'nelisp-pagemap-scan--sys)) (setq calls 0)
(defun nelisp-pagemap-scan--sys (nr a b c d e f)
 (when (and (= nr 16) (= b #xc0606610)) (setq calls (1+ calls)))
 (funcall real-sys nr a b c d e f))
(nelisp-dirty-pages-epoch-end provider)
(signal-test-assert (> calls 1))
(fset 'nelisp-pagemap-scan--sys real-sys)
(signal-test-assert (= (length (dirty-set)) 600))
(setq i 0) (dolist (page (dirty-set)) (signal-test-assert (= page i)) (setq i (+ i 2)))
''',
    "fork": r'''
(setq child-pid (syscall-direct 57 0 0 0 0 0 0))
(signal-test-assert (>= child-pid 0))
(if (= child-pid 0)
 (progn
  ;; Child writes do not hang or affect the parent's COW dirty set.
  (ptr-write-u64 p (* 5 4096) 234)
  (signal-test-assert (eq (nelisp-dirty-pages-epoch-end provider) 'all-dirty))
  (signal-test-assert (= (length (dirty-set)) 1200))
  (nelisp-dirty-pages-close provider)
  (syscall-direct 60 0 0 0 0 0 0))
 (progn
  (setq status (alloc-bytes 8 8))
  (signal-test-assert (= (syscall-direct 61 child-pid status 0 0 0 0) child-pid))
  (signal-test-assert (= (ptr-read-u32 status 0) 0))
  (ptr-write-u64 p (* 7 4096) 345)
  (nelisp-dirty-pages-epoch-end provider)
  (signal-test-assert (equal (dirty-set) '(7)))))
''',
    "threads": sig.CASES["foreign-tid"].replace(
        "(nelisp-write-tracker-protect track)",
        "(setq state (syscall-direct 9 0 4096 3 34 -1 0))").replace(
        "(setq threads 0)\n(while (< threads 16)\n (signal-test-assert",
        "(nelisp-dirty-pages-epoch-end provider)\n(setq threads 0)\n(while (< threads 16)\n (signal-test-assert").replace(
        "(signal-test-assert (nelisp-write-tracker-dirty-p track threads))",
        "(signal-test-assert (= (nelisp-dirty-pages-find-next-set provider threads) threads))")
        + "\n(signal-test-assert (not (nelisp-dirty-pages-find-next-set provider 16)))\n",
    "fallback-mprotect": r'''
(signal-test-assert (= (length (plist-get provider :fallback-errors)) 1))
(ptr-write-u64 p 4096 321)
(nelisp-dirty-pages-epoch-end provider)
(signal-test-assert (equal (dirty-set) '(1)))
''',
    "fallback-all": r'''
(signal-test-assert (= (length (plist-get provider :fallback-errors)) 2))
(ptr-write-u64 p 0 123)
(signal-test-assert (eq (nelisp-dirty-pages-epoch-end provider) 'all-dirty))
(signal-test-assert (= (length (dirty-set)) 1200))
''',
    "scan-failure": r'''
(setq real-sys (symbol-function 'nelisp-pagemap-scan--sys))
(defun nelisp-pagemap-scan--sys (nr a b c d e f)
 (if (and (= nr 16) (= b #xc0606610)) (error "injected scan EIO")
  (funcall real-sys nr a b c d e f)))
(signal-test-assert (eq (nelisp-dirty-pages-epoch-end provider) 'all-dirty))
(signal-test-assert (= (length (dirty-set)) 1200))
(signal-test-assert (not (plist-get (plist-get provider :handle) :uffd)))
(ptr-write-u64 p 0 987)
(fset 'nelisp-pagemap-scan--sys real-sys)
(signal-test-assert (eq (nelisp-dirty-pages-epoch-begin provider) 'all-dirty))
(signal-test-assert (eq (nelisp-dirty-pages-epoch-end provider) 'all-dirty))
''',
    "partial-open": r'''
;; Failure after WP registration must close descriptors and remove protection.
(nelisp-dirty-pages-epoch-end provider) (nelisp-dirty-pages-close provider)
(setq before (length (directory-files "/proc/self/fd" nil "^[0-9]+$")))
(setq real-sys (symbol-function 'nelisp-pagemap-scan--sys))
(defun nelisp-pagemap-scan--sys (nr a b c d e f)
 (if (= nr 2) (error "injected pagemap EACCES") (funcall real-sys nr a b c d e f)))
(setq failed nil)
(condition-case err (nelisp-dirty-pages-open 'pagemap-scan p (* 1200 4096))
 (error (setq failed t)))
(signal-test-assert failed)
(signal-test-assert (= before (length (directory-files "/proc/self/fd" nil "^[0-9]+$"))))
(ptr-write-u64 p 4096 9)
(fset 'nelisp-pagemap-scan--sys real-sys)
(setq provider (nelisp-dirty-pages-open 'pagemap-scan p (* 1200 4096)))
''',
}

UNAVAILABLE = r'''
(setq real-sys (symbol-function 'nelisp-pagemap-scan--sys))
(defun nelisp-pagemap-scan--sys (nr a b c d e f)
 (if (= nr 323) (error "injected userfaultfd EPERM") (funcall real-sys nr a b c d e f)))
'''
NEGATIVE = r'''
(setq real-scan (symbol-function 'nelisp-pagemap-scan--scan))
(defun nelisp-pagemap-scan--scan (handle initial)
 (funcall real-scan handle initial)
 (unless initial (fillarray (plist-get handle :bits) nil)))
'''


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument('--cpu', type=int, default=0)
    parser.add_argument('--thread-cpu', type=int, help='Second allowed idle CPU for native writer threads')
    parser.add_argument('--case', action='append', choices=list(CASES))
    parser.add_argument('--negative-control', action='store_true')
    args = parser.parse_args()
    if args.cpu not in (0, 1, 2, 3, 15, 31):
        parser.error('choose an allowed idle CPU: 0-3, 15 or 31')
    if args.thread_cpu is None:
        args.thread_cpu = 2 if args.cpu == 0 else 0
    if args.thread_cpu not in (0, 1, 2, 3, 15, 31) or args.thread_cpu == args.cpu:
        parser.error('thread-cpu must be a different allowed idle CPU')
    os.sched_setaffinity(0, {args.cpu})
    (ROOT / '.lane-tmp').mkdir(exist_ok=True)
    work = Path(tempfile.mkdtemp(prefix='pagemap-test-', dir=ROOT / '.lane-tmp'))
    os.environ['TMPDIR'] = str(work)
    sig.generate_helpers(work)
    results = {}
    for name, body in CASES.items():
        if args.case and name not in args.case:
            continue
        mode, provider = 'tracking', 'pagemap-scan'
        pre = NEGATIVE if args.negative_control else ''
        if name.startswith('fallback-'):
            pre += UNAVAILABLE
            provider = 'mprotect' if name == 'fallback-mprotect' else 'all-dirty'
            if provider == 'all-dirty':
                mode = 'all-dirty'
                pre += "(defun nelisp-dirty-pages--mprotect-open (_start _bytes) (error \"injected unsupported platform\"))\n"
        common = COMMON.replace('HELPERS', sig.lisp_string(work / 'helpers.el'))
        common = common.replace('PRE_OPEN', pre).replace('EXPECT_PROVIDER', "'" + provider)
        common = common.replace('EXPECT_MODE', "'" + mode).replace('PROVIDER', "'auto")
        script = work / f'{name}.el'
        script.write_text(common + body + r'''
(nelisp-dirty-pages-close provider)
(ptr-write-u64 p 0 42)
(princ "PASS pagemap-test\n")
''')
        start = time.monotonic()
        try:
            cpus = f'{args.cpu},{args.thread_cpu}' if name == 'threads' else str(args.cpu)
            result = subprocess.run(['taskset', '-c', cpus, str(ROOT / 'target/nelisp'),
                                     '--cold-load-from', str(ROOT / 'build/nemacs-runtime.dump'),
                                     '--load', str(script)], cwd=ROOT, preexec_fn=sig.limits,
                                    env=dict(os.environ, NELISP_HOME=str(ROOT), NELISP_FRONT='core-speed'),
                                    capture_output=True, timeout=40)
            rc, out, err = result.returncode, result.stdout, result.stderr
        except subprocess.TimeoutExpired as ex:
            rc, out, err = 'TIMEOUT', ex.stdout or b'', ex.stderr or b''
        (work / f'{name}.out').write_bytes(out)
        (work / f'{name}.err').write_bytes(err)
        passed = rc == 0 and b'PASS pagemap-test\n' in out and not err
        results[name] = dict(exit=rc, seconds=time.monotonic()-start, passed=passed)
        print(f'{"PASS" if passed else "FAIL"} {name}: exit={rc}')
    evidence = dict(results=results, kernel=os.uname().release, cpu=args.cpu, thread_cpu=args.thread_cpu,
                    binary_sha256=hashlib.sha256((ROOT/'target/nelisp').read_bytes()).hexdigest(),
                    dump_sha256=hashlib.sha256((ROOT/'build/nemacs-runtime.dump').read_bytes()).hexdigest(),
                    source_sha256={str(p): hashlib.sha256((ROOT/p).read_bytes()).hexdigest()
                                   for p in ('lisp/nelisp-dirty-pages.el', 'lisp/nelisp-pagemap-scan.el',
                                             'lisp/nelisp-pagemap-uapi.el',
                                             'test/nelisp-pagemap-scan-test.py')},
                    negative_control=args.negative_control)
    (work / 'results.json').write_text(json.dumps(evidence, indent=2))
    print(f'Evidence: {work.relative_to(ROOT)}')
    raise SystemExit(0 if results and all(r['passed'] for r in results.values()) else 1)


if __name__ == '__main__':
    main()
