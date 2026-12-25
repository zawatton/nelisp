;;; par-fx-retired-dump.el --- Keep an installed native provider's FX dependency -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(when (fboundp 'nelisp--fx-warm-for-dump)
  (let* ((name 'nelisp--secure-hash-helper)
         (fn (nelisp--closure-cons (symbol-function name)))
         (body (nthcdr 3 fn)))
    (nelisp--fx-register name)
    (let ((old (gethash body nelisp--fx-table)))
      (unless (vectorp old) (error "Initial FX compilation failed"))
      ;; Replay bootstrap invalidation without changing the helper or macro.
      ;; Its installed native caller is nelisp--hash-program.
      (nelisp--fx-check-macro 'push)
      (unless (and (aref old 7) (not (gethash body nelisp--fx-table)))
        (error "Stale macro expansion was not retired"))
      (nelisp--fx-warm-for-dump)
      (let ((fresh (gethash body nelisp--fx-table)))
        (unless (and (vectorp fresh) (not (eq fresh old)) (not (aref fresh 7)))
          (error "Dump lost a native provider's FX dependency"))))))
(prin1 (list 'macro-rewarm (secure-hash 'sha1 "abc")))
(terpri)
