#!/usr/bin/env python3
"""Compile and exercise the nonallocating GC provider outside the collector.

This qualifies the adapter, not reached-owner tracing or shadow verification.
All artifacts stay under .lane-tmp. --negative-control omits a real dirty bit
and must fail the same snapshot assertion as a defective production worker.
"""
import argparse
import hashlib
import json
import os
from pathlib import Path
import resource
import subprocess
import tempfile
import time

ROOT = Path(__file__).resolve().parents[1]
COMPILE = r''';;; -*- lexical-binding: t; -*-
(setq load-prefer-newer t)
(require 'nelisp-image-dirty-source)
(require 'nelisp-native-load)
(let ((forms (cdr nelisp-image-dirty-source-provider)))
  (when (getenv "ADAPTER_NEGATIVE")
    (setq forms (cl-subst '(ptr-write-u8 bits (sar page 3) 0)
                         '(ptr-write-u8 bits (sar page 3)
                           (logior (ptr-read-u8 bits (sar page 3))
                                   (shl 1 (logand page 7))))
                         forms :test #'equal)))
  (with-temp-file (getenv "ADAPTER_SOURCE")
    (insert ";;; -*- lexical-binding: t; -*-\n")
    (dolist (form forms) (prin1 form (current-buffer)) (insert "\n"))))
(nelisp-native-load-raw-compile-file
 (getenv "ADAPTER_SOURCE") (getenv "ADAPTER_ARTIFACT") nil
 "image-dirty-adapter-test" (getenv "ADAPTER_BINARY_SHA256"))
(princ "ADAPTER-COMPILE-COMPLETE\n")
'''


def guard(cpu):
    def sample():
        return list(map(int, next(line.split()[1:] for line in
                                 Path('/proc/stat').read_text().splitlines()
                                 if line.startswith(f'cpu{cpu} '))))
    a = sample(); time.sleep(1); b = sample()
    busy = 100 * (1 - (b[3] + b[4] - a[3] - a[4]) / sum(y-x for x, y in zip(a, b)))
    mem = int(next(line.split()[1] for line in Path('/proc/meminfo').read_text().splitlines()
                   if line.startswith('MemAvailable:')))
    if busy >= 10 or mem < 16 * 1024**2:
        raise RuntimeError(f'guard refused cpu{cpu}: busy={busy:.1f}% MemAvailable={mem}KiB')
    return dict(cpu=cpu, busy=busy, mem_available_kib=mem)


def main():
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument('--cpu', type=int, choices=(0, 1, 2, 3), default=1)
    ap.add_argument('--binary', type=Path, default=ROOT / 'target/nelisp')
    ap.add_argument('--negative-control', action='store_true')
    args = ap.parse_args()
    resource.setrlimit(resource.RLIMIT_AS, (8 * 1024**3, 8 * 1024**3))
    work = Path(tempfile.mkdtemp(prefix='image-dirty-adapter-', dir=ROOT / '.lane-tmp'))
    binary = args.binary.resolve()
    sha = hashlib.sha256(binary.read_bytes()).hexdigest()
    env = dict(os.environ, TMPDIR=str(work), NELISP_HOME=str(ROOT), NELISP_FRONT='core-speed',
               ADAPTER_SOURCE=str(work / 'source.el'), ADAPTER_ARTIFACT=str(work / 'adapter.nelr'),
               ADAPTER_BINARY_SHA256=sha)
    env.pop('ADAPTER_NEGATIVE', None)
    if args.negative_control:
        env['ADAPTER_NEGATIVE'] = '1'
    compiler = work / 'compile.el'; compiler.write_text(COMPILE)
    inputs = ('lisp/nelisp-image-dirty-source.el', 'lisp/nelisp-pagemap-uapi.el',
              'test/nelisp-image-dirty-adapter.el', 'test/nelisp-image-dirty-adapter-test.py')
    record = dict(binary_sha256=sha, negative_control=args.negative_control, steps=[],
                  source_sha256={p: hashlib.sha256((ROOT/p).read_bytes()).hexdigest() for p in inputs},
                  dump_sha256=hashlib.sha256((ROOT/'build/nemacs-runtime.dump').read_bytes()).hexdigest())
    commands = [
        [os.environ.get('EMACS', 'emacs-31.1'), '-Q', '--batch', '-L', 'lisp', '-L', 'src',
         '-L', 'scripts', '--load', str(compiler)],
        [str(binary), '--cold-load-from', str(ROOT / 'build/nemacs-runtime.dump'),
         '--load', str(ROOT / 'test/nelisp-image-dirty-adapter.el')],
    ]
    for name, cmd, marker in zip(('compile', 'acceptance'), commands,
                                ('ADAPTER-COMPILE-COMPLETE', 'ADAPTER-ACCEPTANCE-COMPLETE')):
        checked = guard(args.cpu)
        start = time.monotonic()
        result = subprocess.run(['taskset', '-c', str(args.cpu), 'timeout', '180', *cmd],
                                cwd=ROOT, env=env, stdin=subprocess.DEVNULL,
                                capture_output=True, text=True)
        (work / f'{name}.out').write_text(result.stdout)
        (work / f'{name}.err').write_text(result.stderr)
        ok = result.returncode == 0 and marker in result.stdout and not result.stderr
        record['steps'].append(dict(name=name, exit=result.returncode, ok=ok, guard=checked,
                                   seconds=time.monotonic()-start))
        (work / 'result.json').write_text(json.dumps(record, indent=2))
        print(f'{name}: {"PASS" if ok else "FAIL"}; evidence {work}', flush=True)
        if not ok:
            print(result.stderr[-2000:])
            return 1
    if hashlib.sha256(binary.read_bytes()).hexdigest() != sha:
        raise RuntimeError('binary changed during acceptance')
    return 0


if __name__ == '__main__':
    raise SystemExit(main())
