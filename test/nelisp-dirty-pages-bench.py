#!/usr/bin/env python3
"""Benchmark only: mprotect provider versus Linux soft-dirty and async UFFD-WP.

One fresh bounded NeLisp process per sample. No alternative provider is installed.
All use the same prefaulted 64 MiB anonymous mapping, MADV_NOHUGEPAGE, native
scattered stores (odd permutation), and exact page membership validation.
Evidence and generated code stay in .lane-tmp. Run --cpu 0 --repeat 3.
"""
import argparse
import importlib.util
import hashlib
import json
import math
import os
from pathlib import Path
import statistics
import subprocess
import tempfile
import time

ROOT = Path(__file__).resolve().parents[1]
spec = importlib.util.spec_from_file_location("signal_tests", ROOT / "test/nelisp-write-tracker-test.py")
sig = importlib.util.module_from_spec(spec)
spec.loader.exec_module(sig)

GEN = r"""
(require 'nelisp-aot-compiler)
(let ((forms
       '((bench_store (dst n) (let* ((i 0))
           (seq (while (< i n) (seq (ptr-write-u64 dst (* (logand (* i 7919) 16383) 4096) i)
                                     (setq i (+ i 1)))) 0)))
         (bench_check (bits n mode) (let* ((i 0) (actual 0) (expected 0) (bad 0))
           (seq (while (< i 16384)
             (seq (setq actual
                    (if (= mode 0)
                        (if (= (logand (ptr-read-u64 bits (* (sar i 6) 8))
                                       (shl 1 (logand i 63))) 0) 0 1)
                      (if (= (logand (ptr-read-u64 bits (* i 8)) 36028797018963968) 0) 0 1)))
                  (setq expected (if (< (logand (* i BENCH_INVERSE) 16383) n) 1 0))
                  (if (= actual expected) 0 (setq bad (+ bad 1)))
                  (setq i (+ i 1)))) bad)))
         (bench_regions (vec count base bits) (let* ((i 0) (j 0) (end 0) (word 0))
           (seq (while (< i count)
             (seq (setq j (sar (- (ptr-read-u64 vec (* i 24)) base) 12))
                  (setq end (sar (- (ptr-read-u64 vec (+ (* i 24) 8)) base) 12))
                  (while (< j end)
                    (seq (setq word (+ bits (* (sar j 6) 8)))
                         (ptr-write-u64 word 0 (logior (ptr-read-u64 word 0) (shl 1 (logand j 63))))
                         (setq j (+ j 1))))
                  (setq i (+ i 1)))) 0))))))
  (with-temp-buffer
    (dolist (form forms)
      (let* ((unit (nelisp-aot-compile-to-link-unit (cons 'defun form) :arch 'x86_64 :format 'elf))
             (def (car (plist-get unit :defuns)))
             (bytes (substring (plist-get unit :text) (plist-get def :offset)
                               (+ (plist-get def :offset) (plist-get def :size)))))
        (when (or (plist-get unit :relocs) (plist-get unit :extern-symbols)) (error "benchmark import"))
        (insert "\n") (prin1 `(setq ,(car form) ',(append bytes nil)) (current-buffer))))
    (write-region nil nil (getenv "BENCH_HELPERS") t 'silent)))
"""
SETUP = r"""
(setq store (signal-test-code bench_store))
(setq check (signal-test-code bench_check))
(setq regions (signal-test-code bench_regions))
(signal-test-assert (= (syscall-direct 28 p 67108864 15 0 0 0) 0))
;; Demand-zero and THP allocation must not be charged to the tracked stores.
(setq page 0) (while (< page 16384) (ptr-write-u64 p (* page 4096) 0) (setq page (1+ page)))
(setq n BENCH_N)
(setq path (alloc-bytes 64 8))
(ptr-write-bytes path "/proc/self/pagemap") (ptr-write-u8 path 18 0)
(setq pm (syscall-direct 2 path 0 0 0 0 0))
(signal-test-assert (>= pm 0))
(setq buf (syscall-direct 9 0 131072 3 34 -1 0))
(setq bits (syscall-direct 9 0 4096 3 34 -1 0))
(setq vec (syscall-direct 9 0 393216 3 34 -1 0))
(setq arg (syscall-direct 9 0 4096 3 34 -1 0))
"""
MP = r"""
(require 'nelisp-dirty-pages)
(setq provider (list :provider 'mprotect :handle track :epoch nil))
(nelisp-dirty-pages-epoch-begin provider)
(setq t0 (float-time)) (ptr-call store p n 0 0 0 0) (setq writes (- (float-time) t0))
(setq t0 (float-time)) (nelisp-dirty-pages-epoch-end provider)
;; Use the public bulk iterator, validating every returned page.
(setq i (nelisp-dirty-pages-find-next-set provider 0)) (setq count 0)
(while i
 (signal-test-assert (< (logand (* i BENCH_INVERSE) 16383) n))
 (setq count (1+ count)) (setq i (nelisp-dirty-pages-find-next-set provider (1+ i))))
(signal-test-assert (= count n))
(setq collect (- (float-time) t0))
(signal-test-assert (= (ptr-call check (plist-get track :bitmap) n 0 0 0 0) 0))
(setq t0 (float-time)) (nelisp-dirty-pages-epoch-begin provider) (setq reset (- (float-time) t0))
(signal-test-assert (= (ptr-read-u64 state 88) n))
"""
SOFT = r"""
(nelisp-write-tracker-close track)
(ptr-write-bytes path "/proc/self/clear_refs") (ptr-write-u8 path 21 0)
(setq cr (syscall-direct 2 path 1 0 0 0 0)) (signal-test-assert (>= cr 0))
(ptr-write-u8 arg 0 52)
(signal-test-assert (= (syscall-direct 1 cr arg 1 0 0 0) 1))
(setq t0 (float-time)) (ptr-call store p n 0 0 0 0) (setq writes (- (float-time) t0))
(setq t0 (float-time))
(signal-test-assert (= (syscall-direct 17 pm buf 131072 (* (/ p 4096) 8) 0 0) 131072))
(signal-test-assert (= (ptr-call check buf n 1 0 0 0) 0))
(setq collect (- (float-time) t0))
(setq t0 (float-time)) (signal-test-assert (= (syscall-direct 1 cr arg 1 0 0 0) 1))
(setq reset (- (float-time) t0))
(syscall-direct 3 cr 0 0 0 0 0)
"""
SCAN = r"""
(nelisp-write-tracker-close track)
;; USER_MODE_ONLY avoids requiring privileged handling of kernel faults.
(setq uffd (syscall-direct 323 #x80801 0 0 0 0 0))
(if (< uffd 0) (progn (princ (format "UNAVAILABLE userfaultfd %d\n" uffd)) (syscall-direct 60 77 0 0 0 0 0)))
(ptr-write-u64 arg 0 170) (ptr-write-u64 arg 8 40960)
(setq api-rc (syscall-direct 16 uffd #xc018aa3f arg 0 0 0))
(if (< api-rc 0) (progn (princ (format "UNAVAILABLE UFFDIO_API %d\n" api-rc)) (syscall-direct 60 77 0 0 0 0 0)))
(ptr-write-u64 arg 0 p) (ptr-write-u64 arg 8 67108864) (ptr-write-u64 arg 16 2)
(signal-test-assert (= (syscall-direct 16 uffd #xc020aa00 arg 0 0 0) 0))
;; pm_scan_arg, 12 u64s; vector capacity covers every single-page region.
(setq offset 0) (while (< offset 96) (ptr-write-u64 arg offset 0) (setq offset (+ offset 8)))
(ptr-write-u64 arg 0 96) (ptr-write-u64 arg 8 3)
(ptr-write-u64 arg 16 p) (ptr-write-u64 arg 24 (+ p 67108864))
;; Initial WP over every registered page, no output vector/filter.
(signal-test-assert (>= (syscall-direct 16 pm #xc0606610 arg 0 0 0) 0))
(signal-test-assert (= (ptr-read-u64 arg 32) (+ p 67108864)))
(setq t0 (float-time)) (ptr-call store p n 0 0 0 0) (setq writes (- (float-time) t0))
(ptr-write-u64 arg 40 vec) (ptr-write-u64 arg 48 16384)
(ptr-write-u64 arg 72 2) (ptr-write-u64 arg 88 2)
(setq t0 (float-time))
;; Atomic collect-and-reprotect, returning only PAGE_IS_WRITTEN regions.
(setq walk p) (setq scan-calls 0)
(while (< walk (+ p 67108864))
 (ptr-write-u64 arg 16 walk)
 (setq count (syscall-direct 16 pm #xc0606610 arg 0 0 0))
 (signal-test-assert (>= count 0))
 (signal-test-assert (> (ptr-read-u64 arg 32) walk))
 (ptr-call regions vec count p bits 0 0)
 (setq walk (ptr-read-u64 arg 32)) (setq scan-calls (1+ scan-calls)))
(signal-test-assert (= walk (+ p 67108864)))
(signal-test-assert (= (ptr-call check bits n 0 0 0 0) 0))
(setq collect (- (float-time) t0)) (setq reset 0.0)
(syscall-direct 3 uffd 0 0 0 0 0)
"""
TAIL = r"""
(princ (format "BENCH %.9f %.9f %.9f\n" writes collect reset))
(syscall-direct 3 pm 0 0 0 0 0)
"""


def idle(cpu):
    def snap():
        return list(map(int, next(l for l in Path('/proc/stat').read_text().splitlines()
                                 if l.startswith(f'cpu{cpu} ')).split()[1:9]))
    a = snap(); time.sleep(1); b = snap()
    d = [y-x for x, y in zip(a, b)]
    return (d[3]+d[4])/sum(d)


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument('--cpu', type=int, default=0)
    parser.add_argument('--repeat', type=int, default=3)
    parser.add_argument('--percent', type=int, action='append', choices=(1, 5, 10))
    parser.add_argument('--backend', action='append', choices=('mprotect', 'soft-dirty', 'pagemap-scan'))
    parser.add_argument('--negative-control', action='store_true', help='Use an incorrect expected dirty set')
    args = parser.parse_args()
    work = Path(tempfile.mkdtemp(prefix='dirty-bench-', dir=ROOT / '.lane-tmp'))
    sig.generate_helpers(work)
    script = work / 'bench-gen.el'
    script.write_text(GEN.replace('BENCH_INVERSE', str(pow(7919, -1, 16384))))
    result = subprocess.run(['taskset', '-c', str(args.cpu), 'emacs', '--batch', '-Q', '-L', 'lisp', '-L', 'src', '-l', str(script)],
                            cwd=ROOT, env=dict(os.environ, BENCH_HELPERS=str(work/'helpers.el')),
                            preexec_fn=sig.limits, capture_output=True, timeout=60)
    (work/'generate.log').write_bytes(result.stdout+result.stderr)
    if result.returncode:
        raise RuntimeError(f'helper compilation failed: {work}')
    results = {'binary_sha256': hashlib.sha256((ROOT/'target/nelisp').read_bytes()).hexdigest(),
               'dump_sha256': hashlib.sha256((ROOT/'build/nemacs-runtime.dump').read_bytes()).hexdigest(),
               'kernel': os.uname().release, 'range_bytes': 67108864, 'pages': 16384,
               'permutation': 'i*7919 & 16383', 'cpu': args.cpu, 'runs': []}
    bad = False
    for percent in (args.percent or (1, 5, 10)):
        n = round(16384*percent/100)
        for repeat in range(args.repeat):
            names = args.backend or ['mprotect', 'soft-dirty', 'pagemap-scan']
            names = names[repeat % len(names):] + names[:repeat % len(names)]
            for name in names:
                free = int(next(l.split()[1] for l in Path('/proc/meminfo').read_text().splitlines() if l.startswith('MemAvailable:')))
                if free < 16*1048576:
                    raise RuntimeError('MemAvailable < 16 GiB; retry after memory is available')
                before = idle(args.cpu)
                for attempt in range(30):
                    if before >= .95:
                        break
                    print(f'Waiting for CPU {args.cpu}, idle {before:.1%}', flush=True)
                    before = idle(args.cpu)
                if before < .95:
                    raise RuntimeError(f'CPU {args.cpu} busy: {before:.1%}')
                body = SETUP + {'mprotect': MP, 'soft-dirty': SOFT, 'pagemap-scan': SCAN}[name] + TAIL
                if args.negative_control:
                    body = body.replace('(setq collect (- (float-time) t0))', '(setq collect (- (float-time) t0)) (signal-test-assert (= (ptr-call check ' + ('(plist-get track :bitmap)' if name == 'mprotect' else 'buf' if name == 'soft-dirty' else 'bits') + ' (1+ n) ' + ('1' if name == 'soft-dirty' else '0') + ' 0 0 0) 0))')
                body = body.replace('BENCH_N', str(n)).replace('BENCH_INVERSE', str(pow(7919, -1, 16384)))
                run = sig.run_child(work, f'{name}-{percent}-{repeat}', body, args.cpu, size=67108864, timeout=60)
                run.update(provider=name, percent=percent, dirty_pages=n, repeat=repeat, idle_before=before)
                unavailable = [l for l in run['stdout'].splitlines() if l.startswith('UNAVAILABLE ')]
                timing = [l.split()[1:] for l in run['stdout'].splitlines() if l.startswith('BENCH ')]
                if unavailable and run['exit'] == 77:
                    run['unavailable'] = unavailable[0]
                    print(f'{name} {percent}% unavailable: {unavailable[0]}', flush=True)
                else:
                    run['pass'] = (run['exit'] == 0 and not run['stderr'] and len(timing) == 1 and
                                   'PASS signal-test\n' in run['stdout'] and run['entries'] == (n if name == 'mprotect' else 0))
                    if run['pass']:
                        run['seconds'] = dict(zip(('write', 'collect', 'reset'), map(float, timing[0])))
                        run['pass'] = all(math.isfinite(v) and v >= 0 for v in run['seconds'].values())
                    bad |= not run['pass']
                    print(f'{name} {percent}%: {run.get("seconds") if run["pass"] else "FAIL"}', flush=True)
                results['runs'].append(run)
                (work/'results.json').write_text(json.dumps(results, indent=2))
    print(f'Evidence: {work.relative_to(ROOT)}')
    raise SystemExit(1 if bad else 0)


if __name__ == '__main__':
    main()
