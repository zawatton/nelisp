#!/usr/bin/env python3
"""Real signal tests on the pinned speed-line, with observable handler entries.

Run from any cwd: python3 test/nelisp-write-tracker-test.py [--negative-control]
Scratch, generated native code and child evidence stay under ROOT/.lane-tmp.
No C/Rust/ctypes; Python only supervises and reads the shared diagnostic page.
"""
import argparse
import hashlib
import json
import math
import mmap
import os
from pathlib import Path
import resource
import signal
import statistics
import subprocess
import tempfile
import time

ROOT = Path(__file__).resolve().parents[1]


def limits():
    resource.setrlimit(resource.RLIMIT_AS, (8388608 * 1024,) * 2)
    resource.setrlimit(resource.RLIMIT_CORE, (0, 0))


def lisp_string(value):
    return json.dumps(str(value), ensure_ascii=True)


def generate_helpers(work, mutation=None):
    script = work / "helpers-gen.el"
    script.write_text("""
(require 'nelisp-signal-compiler)
(let* ((store (nelisp-signal-compile '(dst value) '(ptr-write-u64 dst 0 value)))
       (unit (nelisp-aot-compile-to-link-unit
              '(defun signal_test_loop (dst count)
                 (let* ((i 0))
                   (seq (while (< i count)
                          (seq (ptr-write-u64 dst (* i 4096) i) (setq i (+ i 1)))) 0)))
              :arch 'x86_64 :format 'elf))
       (def (car (plist-get unit :defuns)))
       (loop (substring (plist-get unit :text) (plist-get def :offset)
                        (+ (plist-get def :offset) (plist-get def :size)))))
  (when (or (plist-get unit :relocs) (plist-get unit :extern-symbols))
    (error "test loop has imports"))
  (setq previous (nelisp-signal-compile '(signo info context state)
                   '(seq (ptr-write-u64 state 88 (+ (ptr-read-u64 state 88) 1))
                         (syscall-direct 10 (ptr-read-u64 state 16) 4096 3 0 0 0))))
  (with-temp-file (getenv "SIGNAL_HELPERS")
    (prin1 `(setq signal-test-store ',(append store nil)) (current-buffer))
    (insert "\\n")
    (prin1 `(setq signal-test-previous ',(append previous nil)) (current-buffer))
    (insert "\\n")
    (prin1 `(setq signal-test-loop ',(append loop nil)) (current-buffer))))
""")
    script.write_text(script.read_text() + r'''
(let* ((unit (nelisp-aot-compile-to-link-unit
              '(defun signal_test_scatter (dst count)
                 (let* ((i 0))
                   (seq (while (< i count)
                          (seq (ptr-write-u64 dst (* i 8192) i) (setq i (+ i 1)))) 0)))
              :arch 'x86_64 :format 'elf))
       (def (car (plist-get unit :defuns)))
       (bytes (substring (plist-get unit :text) (plist-get def :offset)
                         (+ (plist-get def :offset) (plist-get def :size)))))
  (when (or (plist-get unit :relocs) (plist-get unit :extern-symbols)) (error "scatter imports"))
  (with-temp-buffer
    (insert "\n") (prin1 `(setq signal-test-scatter ',(append bytes nil)) (current-buffer))
    (write-region nil nil (getenv "SIGNAL_HELPERS") t 'silent)))
''')
    if mutation:
        old, new = ("(= (ptr-read-u64 state 8) 0)", "(= 0 0)")
        if mutation == "unprotect-whole-range":
            old = "(unprotect-bitmap-range (ptr-read-u64 state 16) (ptr-read-u64 state 24) (ptr-read-u64 state 96))"
            new = "(syscall-direct 10 (ptr-read-u64 state 16) (- (ptr-read-u64 state 24) (ptr-read-u64 state 16)) 3 0 0 0)"
        script.write_text(script.read_text() + r'''
(require 'nelisp-write-tracker-source)
(let* ((source (nelisp-write-tracker-handler-source))
       (broken (cl-subst 'MUTATION_NEW 'MUTATION_OLD source :test #'equal))
       (bytes (nelisp-signal-compile '(signo info context state) broken)))
  (when (equal source broken) (error "mutation matched no form"))
  (with-temp-buffer
    (prin1 `(setq nelisp-write-tracker--handler-code ',(append bytes nil)) (current-buffer))
    (insert "\n")
    (write-region nil nil (getenv "SIGNAL_HELPERS") t 'silent)))
'''.replace('MUTATION_OLD', old).replace('MUTATION_NEW', new))
    env = dict(os.environ, SIGNAL_HELPERS=str(work / "helpers.el"))
    result = subprocess.run(["emacs", "--batch", "-Q", "-L", "lisp", "-L", "src",
                             "-l", str(script)], cwd=ROOT, env=env, preexec_fn=limits,
                            capture_output=True, timeout=60)
    (work / "helpers.log").write_bytes(result.stdout + result.stderr)
    if result.returncode:
        raise RuntimeError(f"helper compilation failed: {work / 'helpers.log'}")


COMMON = r"""
(nemacs-runtime-dump-reinit)
(add-to-list 'load-path (expand-file-name "lisp"))
(require 'nelisp-write-tracker)
(load SIGNAL_HELPERS_PATH nil t t)
(defun signal-test-assert (ok) (unless ok (error "signal test assertion failed")))
(defun signal-test-code (bytes)
  (let ((code (syscall-direct 9 0 4096 3 34 -1 0)) (i 0))
    (dolist (byte bytes) (ptr-write-u8 code i byte) (setq i (1+ i)))
    (signal-test-assert (= (syscall-direct 10 code 4096 5 0 0 0) 0)) code))
(setq p (syscall-direct 9 0 SIGNAL_MAPPING_SIZE 3 34 -1 0))
(signal-test-assert (> p 4096))
SIGNAL_PRE_SETUP
;; Observe recursion after child death without allocating in the handler.
(setq signal-test-real-map (symbol-function 'nelisp-write-tracker--map))
(setq signal-test-first-map t)
(defun nelisp-write-tracker--map (size)
  (if signal-test-first-map
      (progn (setq signal-test-first-map nil)
             (syscall-direct 9 0 size 3 SIGNAL_STATE_FLAGS SIGNAL_STATE_FD 0))
    (funcall signal-test-real-map size)))
(setq action-check (syscall-direct 9 0 4096 3 34 -1 0))
(signal-test-assert (= (syscall-direct 13 11 0 action-check 8 0 0) 0))
(signal-test-assert (= (syscall-direct 131 0 (+ action-check 64) 0 0 0 0) 0))
(setq track (nelisp-write-tracker-register p SIGNAL_RANGE_SIZE))
(setq state (plist-get track :state))
"""

CASES = {
    "native": r"""
(setq store (signal-test-code signal-test-store))
(nelisp-write-tracker-protect track)
(ptr-call store (+ p (* 63 4096)) 321 0 0 0 0)
(ptr-call store (+ p (* 64 4096)) 654 0 0 0 0)
(signal-test-assert (= (ptr-read-u64 p (* 63 4096)) 321))
(signal-test-assert (= (ptr-read-u64 p (* 64 4096)) 654))
(signal-test-assert (nelisp-write-tracker-dirty-p track 63))
(signal-test-assert (nelisp-write-tracker-dirty-p track 64))
(signal-test-assert (not (nelisp-write-tracker-dirty-p track 62)))
""",
    "raw": r"""
(nelisp-write-tracker-protect track)
(ptr-write-u64 p 0 123)
(signal-test-assert (= (ptr-read-u64 p 0) 123))
(signal-test-assert (nelisp-write-tracker-dirty-p track 0))
(signal-test-assert (not (nelisp-write-tracker-dirty-p track 1)))
""",
    "bulk": r"""
(nelisp-write-tracker-protect track)
(ptr-write-bytes (+ p 4088) "abcdefghijklmnopqrstuvwxyz012345")
(signal-test-assert (= (ptr-read-u8 p 4088) 97))
(signal-test-assert (= (ptr-read-u8 p 4119) 53))
(signal-test-assert (equal (ptr-read-bytes (+ p 4088) 32)
                           "abcdefghijklmnopqrstuvwxyz012345"))
(signal-test-assert (nelisp-write-tracker-dirty-p track 0))
(signal-test-assert (nelisp-write-tracker-dirty-p track 1))
(signal-test-assert (not (nelisp-write-tracker-dirty-p track 2)))
""",
    "outside": r"""
(nelisp-write-tracker-protect track)
(signal-test-assert (= (syscall-direct 10 (+ p (* 65 4096)) 4096 0 0 0 0) 0))
(princ "ARMED\n")
(ptr-write-u64 p (* 65 4096) 1)
(error "outside write survived")
""",
    "recursive": r"""
(nelisp-write-tracker-protect track)
(ptr-write-u64 state 72 1)
(princ "ARMED\n")
(ptr-write-u64 p 0 1)
(error "recursive fault survived")
""",
    "read-efault": r"""
(setq path (alloc-bytes 16 8))
(ptr-write-bytes path "/dev/zero") (ptr-write-u8 path 9 0)
(setq fd (syscall-direct 2 path 0 0 0 0 0))
(signal-test-assert (>= fd 0))
(nelisp-write-tracker-protect track)
(signal-test-assert (= (syscall-direct 0 fd p 8 0 0 0) -14))
(signal-test-assert (= (ptr-read-u64 state 88) 0))
(signal-test-assert (not (nelisp-write-tracker-dirty-p track 0)))
;; User-mode write repairs the page; a later kernel write succeeds.
(ptr-write-u64 p 0 987)
(signal-test-assert (= (syscall-direct 0 fd p 8 0 0 0) 8))
(signal-test-assert (= (ptr-read-u64 p 0) 0))
(signal-test-assert (nelisp-write-tracker-dirty-p track 0))
(syscall-direct 3 fd 0 0 0 0 0)
""",
    "epochs": r"""
(nelisp-write-tracker-protect track) (ptr-write-u64 p 0 1)
(signal-test-assert (nelisp-write-tracker-dirty-p track 0))
(nelisp-write-tracker-clear-reprotect track)
(signal-test-assert (not (nelisp-write-tracker-dirty-p track 0)))
(ptr-write-u64 p 0 2)
(signal-test-assert (= (ptr-read-u64 p 0) 2))
(signal-test-assert (nelisp-write-tracker-dirty-p track 0))
""",
}
CASES["chain-previous"] = r'''
(nelisp-write-tracker-protect track)
(signal-test-assert (= (syscall-direct 10 (+ p (* 65 4096)) 4096 0 0 0 0) 0))
(ptr-write-u64 p (* 65 4096) 456)
(signal-test-assert (= (ptr-read-u64 p (* 65 4096)) 456))
(signal-test-assert (= (ptr-read-u64 previous-state 88) 1))
(signal-test-assert (= (ptr-read-u64 state 56) 0))
(ptr-write-u64 p 0 789)
(signal-test-assert (= (ptr-read-u64 p 0) 789))
(signal-test-assert (= (ptr-read-u64 previous-state 88) 1))
'''
CHAIN_SETUP = r'''
(setq previous-state (syscall-direct 9 0 4096 3 34 -1 0))
(ptr-write-u64 previous-state 16 (+ p (* 65 4096)))
(setq address-bytes nil) (setq i 0)
(while (< i 8)
  (setq address-bytes (append address-bytes (list (logand (ash previous-state (* -8 i)) 255))))
  (setq i (1+ i)))
(setq previous-code
      (signal-test-code (append '(72 185) address-bytes signal-test-previous
                                nelisp-write-tracker--restorer-code)))
(setq previous-action (syscall-direct 9 0 4096 3 34 -1 0))
(ptr-write-u64 previous-action 0 previous-code)
(ptr-write-u64 previous-action 8 #x04000004)
(ptr-write-u64 previous-action 16 (+ previous-code 10 (length signal-test-previous)))
(signal-test-assert (= (syscall-direct 13 11 previous-action 0 8 0 0) 0))
'''

CASES["gc-write-api"] = r'''
(nelisp-write-tracker-protect track)
(nelisp-write-tracker-mark-dirty track (+ p 4095) 2)
(signal-test-assert (nelisp-write-tracker-dirty-p track 0))
(signal-test-assert (nelisp-write-tracker-dirty-p track 1))
(signal-test-assert (= (nelisp-write-tracker-find-next-set track 0) 0))
(signal-test-assert (= (nelisp-write-tracker-find-next-set track 1) 1))
(signal-test-assert (not (nelisp-write-tracker-find-next-set track 2)))
(nelisp-write-tracker-unprotect-for-writer track p 8192)
(ptr-write-u64 p 0 12) (ptr-write-u64 p 4096 34)
(signal-test-assert (= (ptr-read-u64 state 88) 0))
(signal-test-assert (nelisp-write-tracker-dirty-p track 1))
(nelisp-write-tracker-mark-all-dirty track)
(signal-test-assert (= (nelisp-write-tracker-find-next-set track 63) 63))
(signal-test-assert (= (nelisp-write-tracker-find-next-set track 64) 64))
(signal-test-assert (not (nelisp-write-tracker-find-next-set track 65)))
'''

CASES["enomem"] = r'''
(nelisp-write-tracker-protect track)
(ptr-write-u64 state 104 1)
(ptr-write-u64 p 0 77)
(signal-test-assert (= (ptr-read-u64 state 56) 0))
(signal-test-assert (nelisp-write-tracker-dirty-p track 64))
(ptr-write-u64 p 4096 88)
(signal-test-assert (= (ptr-read-u64 p 4096) 88))
'''
CASES["sparse-epochs"] = r'''
(nelisp-write-tracker-protect track)
(setq page-index 0)
(while (< page-index 65)
 (ptr-write-u64 p (* page-index 4096) page-index)
 (setq page-index (+ page-index 2)))
;; Count protected bytes: a sparse epoch must not mprotect the whole range RW/RO.
(setq real-sys (symbol-function 'nelisp-write-tracker--sys))
(setq protected-bytes 0)
(when (fboundp 'nelisp-write-tracker--protect-span)
 (setq real-span (symbol-function 'nelisp-write-tracker--protect-span))
 (defun nelisp-write-tracker--protect-span (tracker start bytes)
  (setq protected-bytes (+ protected-bytes bytes)) (funcall real-span tracker start bytes)))
(defun nelisp-write-tracker--sys (nr a b c d e f)
 (when (and (= nr 10) (>= a p) (< a (+ p (* 65 4096))))
  (signal-test-assert (= c 1)) (setq protected-bytes (+ protected-bytes b)))
 (funcall real-sys nr a b c d e f))
(nelisp-write-tracker-clear-reprotect track)
(signal-test-assert (= protected-bytes (* 33 4096)))
(ptr-write-u64 p 0 11)
(when (boundp 'real-span) (fset 'nelisp-write-tracker--protect-span real-span))
(fset 'nelisp-write-tracker--sys real-sys)
'''

CASES["vma-stress"] = r'''
(setq scatter (signal-test-code signal-test-scatter))
(nelisp-write-tracker-protect track)
(setq epoch-index 0)
(while (< epoch-index 3)
 (ptr-call scatter p 65536 0 0 0 0)
 (signal-test-assert (nelisp-write-tracker-dirty-p track 131070))
 (signal-test-assert (not (nelisp-write-tracker-dirty-p track 131071)))
 (nelisp-write-tracker-clear-reprotect track)
 (signal-test-assert (not (nelisp-write-tracker-dirty-p track 0)))
 (setq epoch-index (1+ epoch-index)))
'''

CASES["kernel-write"] = r'''
(setq pipe-fds (alloc-bytes 8 8))
(signal-test-assert (= (syscall-direct 22 pipe-fds 0 0 0 0 0) 0))
(setq read-fd (ptr-read-u32 pipe-fds 0))
(setq write-fd (ptr-read-u32 pipe-fds 4))
(setq data (alloc-bytes 8 8)) (ptr-write-u64 data 0 1234)
(signal-test-assert (= (syscall-direct 1 write-fd data 4 0 0 0) 4))
(syscall-direct 3 write-fd 0 0 0 0 0)
(nelisp-write-tracker-protect track)
(signal-test-assert (= (nelisp-write-tracker-read track read-fd 1 8) -14))
(signal-test-assert (not (nelisp-write-tracker-dirty-p track 0)))
(signal-test-assert (= (nelisp-write-tracker-read track read-fd p 8192) 4))
(signal-test-assert (= (ptr-read-u32 p 0) 1234))
(signal-test-assert (nelisp-write-tracker-dirty-p track 0))
(signal-test-assert (nelisp-write-tracker-dirty-p track 1))
(signal-test-assert (not (nelisp-write-tracker-dirty-p track 2)))
(syscall-direct 3 read-fd 0 0 0 0 0)
'''

CASES["fork-hook"] = r'''
(nelisp-write-tracker-protect track)
(setq child-pid (syscall-direct 57 0 0 0 0 0 0))
(signal-test-assert (>= child-pid 0))
(if (= child-pid 0)
 (progn (nelisp-write-tracker-after-fork-child track)
        (ptr-write-u64 p 0 234)
        (signal-test-assert (not nelisp-write-tracker--current))
        (syscall-direct 60 0 0 0 0 0 0))
 (progn (setq status-ptr (alloc-bytes 8 8))
        (signal-test-assert (= (syscall-direct 61 child-pid status-ptr 0 0 0 0) child-pid))
        (signal-test-assert (= (ptr-read-u32 status-ptr 0) 0))
        (signal-test-assert (= (ptr-read-u64 state 88) 0))
        (ptr-write-u64 p 0 345)
        (signal-test-assert (= (ptr-read-u64 state 88) 1))
        (signal-test-assert (nelisp-write-tracker-dirty-p track 0))))
'''
CASES["foreign-tid"] = r'''
(nelisp-write-tracker-protect track)
;; Naked clone trampoline: parent returns; child stores, atomically publishes
;; completion and exits only itself. No Lisp or allocator runs in the child.
(setq clone-code (signal-test-code
 '(65 84 65 85 73 137 252 73 137 213
   191 0 15 1 0 49 210 69 49 210 69 49 192 184 56 0 0 0 15 5
   72 133 192 116 5 65 93 65 92 195
   73 199 4 36 9 3 0 0 240 73 255 69 0 49 255 184 60 0 0 0 15 5 15 11)))
(setq threads 0)
(while (< threads 16)
 (setq thread-stack (syscall-direct 9 0 131072 3 34 -1 0))
 (signal-test-assert (> (ptr-call clone-code (+ p (* threads 4096))
                                  (+ thread-stack 131072) (+ state 120) 0 0 0) 0))
 (setq threads (1+ threads)))
(while (< (ptr-read-u64 state 120) 16) (syscall-direct 24 0 0 0 0 0 0))
(while (> (length (directory-files "/proc/self/task" nil "^[0-9]+$")) 1)
 (syscall-direct 24 0 0 0 0 0 0))
(setq threads 0)
(while (< threads 16)
 (signal-test-assert (= (ptr-read-u64 p (* threads 4096)) 777))
 (signal-test-assert (nelisp-write-tracker-dirty-p track threads))
 (setq threads (1+ threads)))
'''

CASES["guard-write"] = r'''
(signal-test-assert (= (syscall-direct 10 (+ p 4096) 4096 0 0 0 0) 0))
(nelisp-write-tracker-protect track)
(ptr-write-u64 p 4096 99)
(error "guard write survived")
'''
CASES["read-fault"] = r'''
(signal-test-assert (= (syscall-direct 10 (+ p 4096) 4096 0 0 0 0) 0))
(nelisp-write-tracker-protect track)
(ptr-read-u64 p 4096)
(error "guard read survived")
'''
CASES["fetch-fault"] = r'''
(ptr-write-u8 p 0 195)
(nelisp-write-tracker-protect track)
(ptr-call p 0 0 0 0 0 0)
(error "NX fetch survived")
'''
CASES["signal-mask"] = r'''
(signal-test-assert (= (logand (ptr-read-u64 state 216) 1024) 0))
(signal-test-assert (/= (logand (ptr-read-u64 state 216) 512) 0))
(signal-test-assert (/= (logand (ptr-read-u64 state 216) 8192) 0))
'''

CASES["provider"] = r'''
(require 'nelisp-dirty-pages)
;; The fixture already owns the registration; use the provider's handle shape.
(setq provider (list :provider 'mprotect :handle track :epoch nil))
(signal-test-assert (eq (nelisp-dirty-pages-epoch-begin provider) 'tracking))
(ptr-write-u64 p 4096 55)
(nelisp-dirty-pages-mark-dirty provider (+ p (* 64 4096)) 1)
(nelisp-dirty-pages-epoch-end provider)
(signal-test-assert (= (nelisp-dirty-pages-find-next-set provider 0) 1))
(signal-test-assert (= (nelisp-dirty-pages-find-next-set provider 2) 64))
(signal-test-assert (not (nelisp-dirty-pages-find-next-set provider 65)))
(nelisp-dirty-pages-epoch-begin provider)
(signal-test-assert (not (nelisp-dirty-pages-find-next-set provider 0)))
(nelisp-dirty-pages-epoch-end provider)
'''

CASES["guard-chain"] = r'''
(signal-test-assert (= (syscall-direct 10 (+ p 4096) 4096 0 0 0 0) 0))
(nelisp-write-tracker-protect track)
(signal-test-assert (= (syscall-direct 10 (+ p (* 65 4096)) 4096 0 0 0 0) 0))
(ptr-write-u64 p (* 65 4096) 1)
(ptr-write-u64 p 0 2)
(dolist (span (nelisp-write-tracker--rw-spans track))
 (signal-test-assert (or (<= (cdr span) (+ p 4096)) (>= (car span) (+ p 8192)))))
(signal-test-assert (= (ptr-read-u64 previous-state 88) 1))
'''
CASES["guard-kernel-write"] = r'''
(signal-test-assert (= (syscall-direct 10 (+ p 4096) 4096 0 0 0 0) 0))
(nelisp-write-tracker-protect track)
(setq path (alloc-bytes 16 8)) (ptr-write-bytes path "/dev/zero") (ptr-write-u8 path 9 0)
(setq fd (syscall-direct 2 path 0 0 0 0 0))
(signal-test-assert (= (nelisp-write-tracker-read track fd (+ p 4096) 16) -14))
(signal-test-assert (nelisp-write-tracker-dirty-p track 1))
(signal-test-assert (= (nelisp-write-tracker-read track fd (+ p 4088) 16) 8))
(signal-test-assert (nelisp-write-tracker-dirty-p track 0))
(syscall-direct 3 fd 0 0 0 0 0)
'''

EXPECTED_ENTRIES = {"guard-chain": 1, "guard-kernel-write": 0, "provider": 1, "guard-write": 1, "read-fault": 1, "fetch-fault": 1, "signal-mask": 0, "fork-hook": 0, "foreign-tid": 16, "kernel-write": 0, "vma-stress": 196608, "enomem": 1, "sparse-epochs": 34, "gc-write-api": 0, "chain-previous": 1, "native": 2, "raw": 1, "bulk": 2, "outside": 1,
                    "recursive": 2, "read-efault": 1, "epochs": 2}


def run_child(work, name, body, cpu, negative=False, size=65 * 4096, timeout=15):
    statefile = work / f"{name}.state"
    with statefile.open("w+b") as file:
        file.truncate(4096)
        observer = mmap.mmap(file.fileno(), 4096)
        common = COMMON.replace("SIGNAL_STATE_FD", str(file.fileno()))
        common = common.replace("SIGNAL_STATE_FLAGS", "2" if name == "fork-hook" else "1")
        common = common.replace("SIGNAL_RANGE_SIZE", str(size))
        common = common.replace("SIGNAL_MAPPING_SIZE", str(max(size, 67108864)))
        common = common.replace("SIGNAL_PRE_SETUP", CHAIN_SETUP if name in ("chain-previous", "guard-chain") else "")
        common = common.replace("SIGNAL_HELPERS_PATH", lisp_string(work / "helpers.el"))
        disable = ""
        if negative:
            disable = "(syscall-direct 13 11 (+ state 160) 0 8 0 0)\n"
        script = work / f"{name}.el"
        script.write_text(common + disable + body + "\n(when nelisp-write-tracker--current (nelisp-write-tracker-close track))\n"
                          "(syscall-direct 13 11 0 (+ action-check 32) 8 0 0)\n"
                          "(syscall-direct 131 0 (+ action-check 88) 0 0 0 0)\n"
                          "(setq i 0) (while (< i 32)\n"
                          " (signal-test-assert (= (ptr-read-u8 action-check i)\n"
                          "                        (ptr-read-u8 action-check (+ i 32)))) (setq i (1+ i)))\n"
                          "(setq i 0) (while (< i 24)\n"
                          " (signal-test-assert (= (ptr-read-u8 action-check (+ i 64))\n"
                          "                        (ptr-read-u8 action-check (+ i 88)))) (setq i (1+ i)))\n"
                          "(ptr-write-u64 p 0 42)\n(princ \"PASS signal-test\\n\")\n")
        start = time.monotonic()
        try:
            child = subprocess.run(
                ["taskset", "-c", (f"{cpu},{(cpu+2)%4}" if name == "foreign-tid" else str(cpu)), str(ROOT / "target/nelisp"),
                 "--cold-load-from", str(ROOT / "build/nemacs-runtime.dump"),
                 "--load", str(script)], cwd=ROOT,
                env=dict(os.environ, NELISP_HOME=str(ROOT)), preexec_fn=limits,
                pass_fds=(file.fileno(),), capture_output=True, timeout=timeout)
            rc, out, err = child.returncode, child.stdout, child.stderr
        except subprocess.TimeoutExpired as ex:
            rc, out, err = "TIMEOUT", ex.stdout or b"", ex.stderr or b""
        entries = int.from_bytes(observer[88:96], "little")
        observer.close()
    (work / f"{name}.out").write_bytes(out)
    (work / f"{name}.err").write_bytes(err)
    return dict(exit=rc, entries=entries, seconds=time.monotonic() - start,
                stdout=out.decode(errors="replace"), stderr=err.decode(errors="replace"))


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--cpu", type=int, default=1)
    parser.add_argument("--case", action="append", choices=list(CASES), help="Run only named cases")
    parser.add_argument("--negative-control", action="store_true")
    parser.add_argument("--benchmark", action="store_true")
    parser.add_argument("--mutation", choices=["no-recursion-guard", "unprotect-whole-range"])
    args = parser.parse_args()
    (ROOT / ".lane-tmp").mkdir(exist_ok=True)
    work = Path(tempfile.mkdtemp(prefix="signal-test-", dir=ROOT / ".lane-tmp"))
    (work / "artifacts.json").write_text(json.dumps({
        "binary_sha256": hashlib.sha256((ROOT / "target/nelisp").read_bytes()).hexdigest(),
        "binary_bytes": (ROOT / "target/nelisp").stat().st_size,
        "dump_sha256": hashlib.sha256((ROOT / "build/nemacs-runtime.dump").read_bytes()).hexdigest(),
        "cpu": args.cpu, "negative_control": args.negative_control,
        "mutation": args.mutation,
    }, indent=2))
    generate_helpers(work, args.mutation)
    results = {}
    for name, body in CASES.items():
        if args.case and name not in args.case:
            continue
        result = run_child(work, name, body, args.cpu, args.negative_control,
                           size=536870912 if name == "vma-stress" else 65 * 4096,
                           timeout=180 if name == "vma-stress" else 15)
        expected_rc = -signal.SIGSEGV if name in ("outside", "recursive", "guard-write", "read-fault", "fetch-fault") else 0
        result["pass"] = (result["exit"] == expected_rc and
                          result["entries"] == EXPECTED_ENTRIES[name] and
                          (expected_rc != 0 or "PASS signal-test\n" in result["stdout"]) and
                          not result["stderr"])
        results[name] = result
        print(f"{'PASS' if result['pass'] else 'FAIL'} {name}: "
              f"exit={result['exit']} entries={result['entries']}")
    if args.benchmark and not args.negative_control:
        try:
            benchmark(work, args.cpu, results)
        except (RuntimeError, ValueError) as error:
            results["benchmark"] = {"pass": False, "error": str(error)}
            print(f"FAIL benchmark: {error}")
    (work / "results.json").write_text(json.dumps(results, indent=2))
    print(f"Evidence: {work.relative_to(ROOT)}")
    raise SystemExit(0 if all(r["pass"] for r in results.values()) else 1)


def benchmark(work, cpu, results):
    # Clock is sampled outside native loops, not once per fault. Pre-fault the
    # anonymous pages before measuring to exclude demand-zero page allocation.
    fault_body = r"""
(setq loop-code (signal-test-code signal-test-loop))
(ptr-call loop-code p 16384 0 0 0 0)
(nelisp-write-tracker-clear-reprotect track)
(setq t0 (float-time)) (ptr-call loop-code p 16384 0 0 0 0)
(setq elapsed (- (float-time) t0))
(signal-test-assert (= (ptr-read-u64 p (* 16383 4096)) 16383))
(signal-test-assert (nelisp-write-tracker-dirty-p track 16383))
(setq t0 (float-time)) (nelisp-write-tracker-clear-reprotect track)
(setq epoch (- (float-time) t0))
(princ (format "TIMING %.9f %.9f\n" elapsed epoch))
"""
    control_body = r"""
(setq loop-code (signal-test-code signal-test-loop))
(ptr-call loop-code p 16384 0 0 0 0)
(setq t0 (float-time)) (ptr-call loop-code p 16384 0 0 0 0)
(setq elapsed (- (float-time) t0))
(signal-test-assert (= (ptr-read-u64 p (* 16383 4096)) 16383))
(signal-test-assert (not (nelisp-write-tracker-dirty-p track 16383)))
(princ (format "TIMING %.9f\n" elapsed))
"""
    runs, samples = [], []
    for i in range(3):
        pair = {}
        for kind in (["fault", "control"] if i % 2 == 0 else ["control", "fault"]):
            def cpu_snapshot():
                line = next(line for line in Path("/proc/stat").read_text().splitlines()
                            if line.startswith(f"cpu{cpu} "))
                return list(map(int, line.split()[1:9]))
            before = cpu_snapshot()
            time.sleep(1)
            after = cpu_snapshot()
            delta = [b-a for a, b in zip(before, after)]
            idle = (delta[3] + delta[4]) / sum(delta)
            if idle < 0.95:
                raise RuntimeError(f"CPU {cpu} is not idle: {100*idle:.1f}%")
            body = fault_body if kind == "fault" else control_body
            run = run_child(work, f"benchmark-{i}-{kind}", body, cpu,
                            size=67108864, timeout=60)
            run["idle_before_pct"] = 100 * idle
            timings = [list(map(float, line.split()[1:]))
                       for line in run["stdout"].splitlines() if line.startswith("TIMING ")]
            expected_entries = 16384 if kind == "fault" else 0
            run["pass"] = (run["exit"] == 0 and run["entries"] == expected_entries and
                           not run["stderr"] and "PASS signal-test\n" in run["stdout"] and
                           len(timings) == 1 and
                           len(timings[0]) == (2 if kind == "fault" else 1))
            runs.append(run)
            pair[kind] = timings[0] if run["pass"] else None
        if pair["fault"] and pair["control"]:
            samples.append([pair["fault"][0], pair["control"][0], pair["fault"][1]])
    result = {"runs": runs}
    result["pass"] = (len(samples) == 3 and all(run["pass"] for run in runs) and
                      all(all(math.isfinite(v) and v > 0 for v in sample) and
                          sample[0] > sample[1] for sample in samples))
    result["samples_seconds"] = samples
    if result["pass"]:
        result["median_fault_ns"] = statistics.median((a-b)*1e9/16384 for a, b, _ in samples)
        result["median_epoch_ms"] = statistics.median(c*1e3 for _, _, c in samples)
        print(f"TIMING first-write median {result['median_fault_ns']:.1f} ns; "
              f"64 MiB clear/protect median {result['median_epoch_ms']:.3f} ms")
    else:
        print("FAIL benchmark")
    results["benchmark"] = result


if __name__ == "__main__":
    main()
