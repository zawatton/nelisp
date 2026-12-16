;;; standalone-worker-status-check.el --- Worker result publication -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Run after standalone-worker-first-call-check.el in the same fresh process.
(let* ((shared (nelisp-thread-shared-alloc 64))
       (result (+ shared 8)) (done (+ shared 32)) (checks 0))
  (unless (> shared 0) (error "Worker status allocation"))
  (dolist (case '((0 . 0) (-2 . -2) (nil . -1002)))
    (ptr-write-u64 result 0 99)
    (ptr-write-u64 done 0 0)
    (unless (> (nelisp-thread-spawn 2 0 (car case) result done) 0)
      (error "Worker status spawn"))
    (nelisp-thread-join done 1)
    (unless (= (nelisp-thread-atomic-read result) (cdr case))
      (error "Worker status publication: %S" case))
    (setq checks (1+ checks)))
  (unless (= checks 3) (error "Incomplete worker status check"))
  (princ "WORKER-STATUS checked=3 PASS\n"))
