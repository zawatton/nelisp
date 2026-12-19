;;; nk-value.el --- Immediate native value forms -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(defun nk-value--immediate-forms ()
  "Build immediate forms lazily, preserving layout-helper evaluation time."
  `(;; NK: nl_val_is_imm -- Test the existing immediate representation bit.
    ;; ARGS: v=tagged WORD
    ;; RETURNS: raw low bit (0 or 1)
    ;; PRE: v is a valid WORD
    ;; EFFECTS: none; no allocation, GC or signal
    ;; COST: O(1)
    ;; GNU: INTTYPE/pointer tag classification in lisp.h; NeLisp encoding
    ;; REF: (logand v 1)
    ;; DIFF: identical ordered arena forms and executable; audit dump identity
    ;; ABI: nk-v1; WORD input/raw scalar result
    (defun nl_val_is_imm (v) (logand v 1))
    ;; NK: nl_val_int -- Decode the existing fixnum WORD.
    ;; ARGS: v=tagged fixnum WORD
    ;; RETURNS: raw signed integer
    ;; PRE: low two bits of v are 01
    ;; EFFECTS: none; no allocation, GC or signal
    ;; COST: O(1)
    ;; GNU: XFIXNUM (lisp.h); different tag width
    ;; REF: (ash v -2)
    ;; DIFF: identical ordered arena forms and executable; audit dump identity
    ;; ABI: nk-v1; WORD input/raw signed result
    (defun nl_val_int (v) (sar v 2))
    ;; NK: nl_imm_int -- Encode an existing fixnum WORD.
    ;; ARGS: n=raw signed integer in the fixnum range
    ;; RETURNS: tagged WORD
    ;; PRE: n is representable as an i62 fixnum
    ;; EFFECTS: none; no allocation, GC or signal
    ;; COST: O(1)
    ;; GNU: make_fixnum (lisp.h); different tag width
    ;; REF: (logior (ash n 2) 1)
    ;; DIFF: identical ordered arena forms and executable; audit dump identity
    ;; ABI: nk-v1; raw signed input/WORD result
    (defun nl_imm_int (n) ,(nelisp-value-layout-fixnum 'n))
    ;; NK: nl_imm_nil -- Return the nil WORD.
    ;; ARGS: none
    ;; RETURNS: tagged WORD 3
    ;; PRE: current WORD layout
    ;; EFFECTS: none; no allocation, GC or signal
    ;; COST: O(1)
    ;; GNU: Qnil; different representation
    ;; REF: 3
    ;; DIFF: identical ordered arena forms and executable; audit dump identity
    ;; ABI: nk-v1; WORD result
    (defun nl_imm_nil () ,(nelisp-value-layout-constant :nil))
    ;; NK: nl_imm_t -- Return the t WORD.
    ;; ARGS: none
    ;; RETURNS: tagged WORD 7
    ;; PRE: current WORD layout
    ;; EFFECTS: none; no allocation, GC or signal
    ;; COST: O(1)
    ;; GNU: Qt; different representation
    ;; REF: 7
    ;; DIFF: identical ordered arena forms and executable; audit dump identity
    ;; ABI: nk-v1; WORD result
    (defun nl_imm_t () ,(nelisp-value-layout-constant :t))))
(nk-registry-register 'value-immediate #'nk-value--immediate-forms)
(provide 'nk-value)
