;;; nk-mem.el --- Leaf native memory forms -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(defun nk-mem--alignment-forms ()
  "Return the existing alignment word at its original insertion site."
  '(;; NK: nl_align_up -- Round a nonnegative byte extent up to alignment.
    ;; ARGS: n=raw byte extent; a=raw byte alignment
    ;; RETURNS: raw aligned byte extent
    ;; PRE: n>=0; a is a positive power of two; n+a-1 fits a machine word
    ;; EFFECTS: none; no allocation, GC or signal
    ;; COST: O(1)
    ;; GNU: ROUNDUP (lisp.h); arithmetic counterpart, not ABI
    ;; REF: (logand (+ n (1- a)) (- a))
    ;; DIFF: identical ordered arena forms and executable; audit dump identity
    ;; ABI: nk-v1; raw scalar arguments/result
    (defun nl_align_up (n a) (logand (+ n (- a 1)) (- 0 a)))))
(nk-registry-register 'mem-align #'nk-mem--alignment-forms)
(provide 'nk-mem)
