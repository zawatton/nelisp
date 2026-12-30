;;; nelisp-cc-cons-construct.el --- Doc 101 §101.D cons constructor swap  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton

;; This file is not part of GNU Emacs.

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Doc 101 §101.D moves `(cons A B)' construction into a
;; AOT-compiled elisp object.  The body allocates a fresh
;; `NlConsBox', copies the caller-owned car/cdr Sexp slots into the
;; box, and writes `Sexp::Cons(box)' into the caller-owned result
;; slot.

;;; Code:

(defconst nelisp-cc-cons-construct--source
  '(seq
    (defun nelisp_cons_construct (arg0 arg1 result-slot)
     ;; arg0: *const Sexp pointing at the car value (= caller-owned,
     ;; will be cloned into the box).
     ;; arg1: *const Sexp pointing at the cdr value.
     ;; result-slot: *mut Sexp 32-byte slot — will hold the new
     ;; Sexp::Cons(_).
     ;;
     ;; MVP refcount note: this constructor assumes the caller passes
     ;; owned Sexp values whose inner boxed payloads already carry the
     ;; needed refcount bumps on the Rust side.  The raw 32-byte copies
     ;; here do not call `nl_rc_inc'; a future §101.D.2 stage can make
     ;; the copies refcount-aware if profiling justifies the extra cost.
     ;; Doc 146 §3.0: build via the immediate-aware set-car/set-cdr ops so that
     ;; ARG0/ARG1 may be value WORDS (immediate) as well as slot pointers.  For
     ;; slot pointers set-car/cdr do the byte-identical raw copy (= the old
     ;; cons-make), so this is behaviour-preserving; for immediate words they
     ;; materialise the storage Sexp.  Replaces (cons-make arg0 arg1 result-slot).
     (let ((box (extern-call nl_alloc_consbox)))
       (seq (extern-call nl_consbox_set_car box arg0)
            (extern-call nl_consbox_set_cdr box arg1)
            (ptr-write-u64 result-slot 0 7)
            (ptr-write-u64 (+ result-slot 8) 0 box)
            (ptr-write-u64 (+ result-slot 16) 0 0)
            (ptr-write-u64 (+ result-slot 24) 0 0)
            result-slot)))
    ;; Doc 215 builtin word ABI: the cons WORD; the direct slot writer stays
    ;; for hot callers.  Doc 216 S2.1: the WORD is the payload | 2, like
    ;; GNU's Fcons result, with no 32-byte header view.
    (defun nelisp_cons_construct_w (arg0 arg1 _pad)
      ;; Fcons (alloc.c:2599): take a cell, store car and cdr.  A word that is not a legacy
      ;; 32-byte view (low bits not 000) is stored as `nl_val_clone_into' would store it.
      (let* ((cell (extern-call nl_cons_alloc))
             (box (if (= cell 0) (alloc-bytes 16 8) cell)))
        (seq (if (if (vw-isnt view arg0) (vw-isnt view arg1) 0)
                 (seq (ptr-write-u64 box 0 arg0) (ptr-write-u64 box 8 arg1))
               ;; A legacy view is cloned into a fresh box, an allocation: seed the cell
               ;; with Nil first, as nl_alloc_consbox did, so it is a live-looking cons
               ;; whatever happens before both words are stored.
               (seq (ptr-write-u64 box 0 (vw-nil)) (ptr-write-u64 box 8 (vw-nil))
                    (extern-call nl_consbox_set_car box arg0)
                    (extern-call nl_consbox_set_cdr box arg1)))
             (vw-ref cons box)))))
  "AOT source for the Doc 101 §101.D cons constructor swap.")

(provide 'nelisp-cc-cons-construct)

;;; nelisp-cc-cons-construct.el ends here
