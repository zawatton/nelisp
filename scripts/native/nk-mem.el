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
(defun nk-mem--cstr-forms ()
  "Return the existing NUL-terminated byte-length family."
  '((defun nl_cstr_len_loop (ptr n)
       (if (= (heap-read-u8 ptr n) 0)
           n
         (nl_cstr_len_loop ptr (+ n 1))))
     (defun nl_cstr_len (ptr)
       (if (= ptr 0) 0 (nl_cstr_len_loop ptr 0)))))
(nk-registry-register 'mem-cstr #'nk-mem--cstr-forms)
(provide 'nk-mem)
