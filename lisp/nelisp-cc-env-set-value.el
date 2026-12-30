;;; nelisp-cc-env-set-value.el --- Wave a-2: Env::set_value AOT .o  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton

;; This file is not part of GNU Emacs.

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Wave a-2 — `Env::set_value' body migrated to AOT elisp .o.
;; Replaces the 10-LOC Rust body in
;; `build-tool/src/eval/env_helpers.rs::Env::set_value'.
;;
;; Algorithm (= literal transcription of the Rust body):
;;
;;   1. Constant guard: `nelisp_mirror_is_constant(mirror-ptr, name-ptr)'
;;      returns 1 if the symbol is marked constant.  If so, return 1
;;      (= setting-constant error sentinel).
;;
;;   2. Check frame stack: `nelisp_frame_stack_find(frames-ptr, name-ptr)'
;;      → i64 cell-ptr.  If non-zero (= lexical binding exists):
;;      use `cell-set-value(cell-ptr, val-ptr)' to overwrite it
;;      (refcount-safe via `nl_cell_set_value' Rust helper), return 0.
;;
;;   3. Mirror write (global variable path):
;;      `nelisp_mirror_set_value_or_insert(mirror-ptr, name-ptr,
;;       scratch-vec-ptr, 0)' — auto-vivifies if not present.
;;      Return 0.
;;
;; Signature:
;;   (nelisp_env_set_value MIRROR-PTR FRAMES-PTR NAME-PTR
;;                         VAL-PTR SCRATCH-PTR _PAD)
;;     MIRROR-PTR  : *const Sexp — Env::globals_record.
;;     FRAMES-PTR  : *const Sexp — Env::frames_record.
;;     NAME-PTR    : *const Sexp — Sexp::Symbol name to set.
;;     VAL-PTR     : *const Sexp — new value Sexp.
;;     SCRATCH-PTR : *const Sexp — 11-slot scratch vector (pre-built by
;;                                  the Rust thin wrapper, slot 7 = value,
;;                                  slot 8 = unbound_marker, slot 5 =
;;                                  symbol-entry tag).
;;     _PAD        : i64         — alignment padding (even arity).
;;   Returns: i64.  0 = ok, 1 = error (setting-constant).
;;
;; ABI:
;;   All defun arities are even (2, 4, or 6) — rsp ≡ 0 mod 16 ✓.
;;   Base frame/constant paths preserve the established extern-call order.
;;   Mirror-miss alias routing performs an entry lookup, a candidate check,
;;   and (only for a real alias) bounded resolution plus canonical frame and
;;   constant checks before writing the terminal entry.
;;
;; ABI deps:
;;   §111.E #6  nelisp_mirror_is_constant        — constant flag check
;;   §111.E #24 nelisp_frame_stack_find          — lexical frame walk
;;   §111.D     cell-set-value                   — NlCell refcount-safe write
;;   Doc 119    nelisp_mirror_set_value_or_insert — mirror write+vivify

;;; Code:

(defconst nelisp-cc-env-set-value--source
  '(seq
    ;; nelisp_env_setv_cell_hit
    ;;
    ;; Frame hit path: write val-ptr into the lexical NlCell at cell-ptr.
    ;;
    ;; cell-ptr: i64 = *const Sexp pointing at Sexp::Cell(_) (from
    ;;           nelisp_frame_stack_find — the CDR slot of the inner
    ;;           (NAME . CELL) pair).
    ;; val-ptr:  *const Sexp — new value.
    ;;
    ;; `cell-set-value' delegates to `nl_cell_set_value' on the Rust
    ;; side which calls `NlCellRef::set_value' (= refcount-aware drop +
    ;; write via `Sexp::clone' of the new value).  Always returns 0 (ok).
    ;;
    ;; Arity 2 (even) ✓.
    (defun nelisp_env_setv_cell_hit (cell-ptr val-ptr)
      ;; GNU Fsetq stores through the binding (Fsetcdr, eval.c:496-501): a Cell WORD that
      ;; holds a plain value (header bit 8 clear: not a binding pair's) takes a canonical
      ;; value WORD (the low three bits not zero: no legacy view) in one store.
      (if (if (vw-is vectorlike cell-ptr)
              (if (= (logand (shr (ptr-read-u64 (vw-addr vectorlike cell-ptr) 0) 8) 1) 0)
                  (vw-isnt view val-ptr)
                0)
            0)
          (seq (ptr-write-u64 (+ cell-ptr (vw-off vectorlike 8)) 0 val-ptr) 0)
        (and (nl_cell_set_w cell-ptr val-ptr) 0)))

    ;; nelisp_env_setv_mirror
    ;;
    ;; Mirror write path (frame miss): write or vivify via
    ;; `nelisp_mirror_set_value_or_insert'.
    ;;
    ;; mirror-ptr:  *const Sexp.
    ;; name-ptr:    *const Sexp.
    ;; scratch-ptr: *const Sexp — pre-built scratch vector.
    ;; _pad:        i64.
    ;;
    ;; -4 is the mirror guard's refusal sentinel.  Translate it to the
    ;; evaluator's ordinary rc=1 error so `condition-case' can catch the
    ;; already-stashed `nelisp-worker-mirror-mutation' signal.  The runtime
    ;; return is threaded through an argument, not a cc-unit let binding.
    (defun nelisp_env_setv_mirror_finish (set-rv _pad)
      (if (= set-rv (- 0 4)) 1 0))

    ;; Arity 4 (even) ✓; extern-call result is consumed as a helper arg ✓.
    (defun nelisp_env_setv_mirror (mirror-ptr name-ptr scratch-ptr _pad)
      (nelisp_env_setv_mirror_finish
       (extern-call nelisp_mirror_set_value_or_insert
                    mirror-ptr name-ptr scratch-ptr 0)
       0))

    ;; perf/call-overhead: mirror path that builds the 11-slot scratch
    ;; vector ITSELF (via env-leaves-bind's `nl_env_build_scratch'), so the
    ;; caller does not have to allocate it up front on every `setq'.  The
    ;; scratch is only consumed by `nelisp_mirror_set_value_or_insert' on
    ;; this frame-miss path; a lexical (frame-hit) `setq' never needed it.
    ;; Arity 4 (even) ✓.
    (defun nelisp_env_setv_mirror_lazy (mirror-ptr name-ptr val-ptr unbound-ptr)
      ;; Existing entries need neither the insertion vector nor its box.
      ;; Keep the same worker mutation guard on both update and insert.
      (let ((entry (extern-call nelisp_mirror_lookup_entry mirror-ptr name-ptr)))
        (if (= entry 0)
            (let ((scratch (alloc-bytes (vw-slot) 8)))
              (and (extern-call nl_env_build_scratch val-ptr unbound-ptr scratch)
                   (nelisp_env_setv_mirror mirror-ptr name-ptr scratch 0)))
          (if (= (extern-call nl_thread_mirror_mutation_guard mirror-ptr name-ptr) 1)
              1
            ;; Doc 226 D5/D9: the store converts or refuses a FORWARDED
            ;; value as GNU store_symval_forwarding does (data.c:1470); 1
            ;; after the stashed signal.
            (if (= (nl_ent_set entry 0 val-ptr) 1) 0 1)))))

    (defun nelisp_env_setv_automatic_local (mirror frames name)
      ;; Only a localized terminal without a current local reaches here.
      ;; Lisp owns registration; the setter merely calls the stored provider.
      (let* ((entry (extern-call nelisp_mirror_lookup_entry mirror name)))
        (if (if (= entry 0) 0
              (if (> (nl_ent_n entry) 5)
                  (= (nelisp_env_entry_slot_tag entry 5) 8) 0))
            (let* ((redirect (nl_ent_w entry 5)))
              (if (> (vector-len redirect) 2)
                  (let* ((buffer (extern-call nelisp_env_lookup_value_w
                                              mirror frames (nl_vector_slot_word redirect 0) 0)))
                    (if (= (extern-call nl_sb_default_bound_here frames name buffer) 1) 0
                      (let* ((out (alloc-bytes (vw-slot) 8)))
                        (extern-call bf_apply_named_1 (- frames 32)
                                     (nl_vector_slot_word redirect 2) name out))))
                0))
          0)))

    ;; On a frame miss, route an existing alias to its canonical variable.
    ;; SCRATCH-PTR=0 selects the lazy mirror writer; nonzero preserves the
    ;; caller's already-built write scratch. Nonaliases are routed without
    ;; allocating resolver scratch or a value scratch on the lazy path.
    (defun nelisp_env_setv_alias_or_mirror
        (mirror-ptr frames-ptr name-ptr val-ptr scratch-ptr unbound-ptr
                    dynamic-only-p _pad)
      (let ((entry (extern-call nelisp_mirror_lookup_entry mirror-ptr name-ptr)))
        (if (= entry 0)
            (if (= scratch-ptr 0)
                (nelisp_env_setv_mirror_lazy mirror-ptr name-ptr val-ptr unbound-ptr)
              (nelisp_env_setv_mirror mirror-ptr name-ptr scratch-ptr 0))
          (let ((candidate (nelisp_env_alias_slot_candidate entry 0)))
            (if (and (= candidate 3)
                     (if (> (nl_ent_n entry) 5)
                         (= (nelisp_env_entry_slot_tag entry 5) 0) 1))
                (if (= scratch-ptr 0)
                    (nelisp_env_setv_mirror_lazy
                     mirror-ptr name-ptr val-ptr unbound-ptr)
                  (nelisp_env_setv_mirror mirror-ptr name-ptr scratch-ptr 0))
              (if (and (/= candidate 0) (/= candidate 3))
                  1
                (let ((canonical-address (alloc-bytes 8 8))
                      (status 1))
                  (setq status
                        (nelisp_env_variable_canonicalize
                         mirror-ptr frames-ptr entry name-ptr canonical-address 0))
                  (if (= status 0)
                      (let* ((canonical-ptr (alloc-bytes (vw-slot) 8))
                             (copied (nl_sexp_clone_into
                                      (heap-read-u64 canonical-address 0) canonical-ptr))
                             (auto-rc (nelisp_env_setv_automatic_local
                                       mirror-ptr frames-ptr canonical-ptr))
                             ;; Registration can publish a private local cell.
                             (again (if (= auto-rc 0)
                                        (nelisp_env_variable_canonicalize
                                         mirror-ptr frames-ptr
                                         (extern-call nelisp_mirror_lookup_entry
                                                      mirror-ptr canonical-ptr)
                                         canonical-ptr canonical-address 0) 1))
                             (canonical-ptr (if (= again 0)
                                                (heap-read-u64 canonical-address 0)
                                              canonical-ptr))
                             (cell-ptr
                              (extern-call nelisp_frame_stack_find_kind
                                           frames-ptr canonical-ptr 1 0)))
                        ;; Watcher-enabled semantic writes already pass the
                        ;; canonical name through nl_n3_notify before here.
                        (if (/= again 0)
                            (setq status 1)
                          (if (= (extern-call nelisp_mirror_is_constant
                                            mirror-ptr canonical-ptr) 1)
                            (seq (extern-call bf_setting_constant name-ptr)
                                 (setq status 1))
                          (if (= cell-ptr 0)
                              (if (= scratch-ptr 0)
                                  (setq status
                                        (nelisp_env_setv_mirror_lazy
                                         mirror-ptr canonical-ptr val-ptr unbound-ptr))
                                (setq status
                                      (nelisp_env_setv_mirror
                                       mirror-ptr canonical-ptr scratch-ptr 0)))
                            (setq status
                                  (nelisp_env_setv_cell_hit cell-ptr val-ptr))))))
                    (setq status 1))
                  (dealloc-bytes canonical-address 8 8)
                  status)))))))

    ;; perf/call-overhead: `nelisp_env_set_value' minus the pre-built
    ;; scratch argument.  Same guard order and same results as
    ;; `nelisp_env_set_value' below (name check -> constant refusal ->
    ;; frame hit writes the cell -> frame miss writes the mirror); the only
    ;; difference is WHEN the mirror scratch vector is allocated: lazily,
    ;; on the miss path, instead of by every caller before the lookups.
    ;; `nl_env_set_value' (env-leaves-bind) delegates here; the reader
    ;; build injects the same mutation-epoch bump into both entries.
    ;; Arity 6 (even) ✓.
    (defun nelisp_env_set_value_lazy
        (mirror-ptr frames-ptr name-ptr val-ptr unbound-ptr _pad)
      (if (= (nelisp_env_set_value_name_ok name-ptr) 0)
          1
        ;; A symbol with a lexical binding is no constant and not localized: the
        ;; binding's Cell is set at once.  LEX is that Cell, 0 for no lexical
        ;; binding, -1 for a shape the loop leaves to the general code.
        (let* ((first -1))
          (seq
           ;; Same first-frame guard as the lexical reader. Only an actual
           ;; Cell is writable here; hybrid bindings keep their promotion path.
           (if (vw-is vectorlike name-ptr)
               (let* ((rec (if (vw-is vectorlike frames-ptr) (vw-addr vectorlike frames-ptr)
                             (ptr-read-u64 frames-ptr 8)))
                      (depth (vw-fixnum-sar (ptr-read-u64 rec 24)))
                      (backing (ptr-read-u64 rec 16)))
                 (if (if (> depth 0) (vw-is vectorlike backing) 0)
                     (let* ((frame (ptr-read-u64 (+ backing (vw-off vectorlike 8)) (* (- depth 1) 8))))
                       (if (vw-is vectorlike frame)
                           (let* ((hdr (ptr-read-u64 (vw-addr vectorlike frame) 0)))
                             (if (if (= (logand hdr 63) 12)
                                     (if (>= hdr 512) (vw-is immediate (ptr-read-u64 frame (vw-off vectorlike 24))) 1)
                                   0)
                                 (let* ((cur (ptr-read-u64 frame (vw-off vectorlike 16))))
                                   (while (vw-is cons cur)
                                     (let* ((pair (ptr-read-u64 (vw-addr cons cur) 0)))
                                       (seq
                                        (setq cur (ptr-read-u64 cur (vw-off cons 8)))
                                        (if (vw-is cons pair)
                                            (let* ((key (ptr-read-u64 (vw-addr cons pair) 0)))
                                              (if (= key name-ptr)
                                                  (let* ((v (ptr-read-u64 pair (vw-off cons 8))))
                                                    (seq
                                                     (setq cur (vw-nil))
                                                     (if (vw-is vectorlike v)
                                                         (if (= (logand (ptr-read-u64 (vw-addr vectorlike v) 0) 63) 11)
                                                             (setq first v) 0)
                                                       0)))
                                                (if (vw-is vectorlike key) 0 (setq cur (vw-nil)))))
                                          0)))))
                               0))
                         0))
                   0))
             0)
           (let* ((lex (if (= first -1)
                           (extern-call nl_lex_walk frames-ptr name-ptr 0)
                         first)))
          (if (> lex 0)
              (nelisp_env_setv_cell_hit lex val-ptr)
            ;; No lexical binding: GNU's Fsetq calls Fset, whose set_internal refuses a
            ;; constant.  A keyword is one (it may only be set to itself), asked after the
            ;; lexical lookup, not before it.
            (if (= (bf_keyword_raw name-ptr) 1)
                (if (= (wf_bytecode_w_eqw name-ptr val-ptr) 1) 0
                  (bf_setting_constant name-ptr))
            ;; One lookup of the symbol's object serves the constant refusal (its
            ;; trapped_write, data.c set_internal) and the LOCALIZED test.
            (let* ((direct (if (= lex 0)
                           (extern-call nl_sym_set_w (- frames-ptr 32) name-ptr val-ptr)
                         1)))
              (if (= direct 0) 0
                (if (= direct 2) 1
                  (let* ((entry (extern-call nelisp_mirror_lookup_entry_owned mirror-ptr name-ptr)))
              (if (if (= entry 0) 0
                    (if (= (nl_so_p entry) 1)
                        (= (logand (sar (heap-read-u64 (vw-addr vectorlike entry) 0) 10) 3) 1)
                      (= (nl_val_tag (nl_ent_w entry 3)) 1)))
                  ;; set_internal (data.c) on a NOWRITE symbol: setting-constant.
                  (bf_setting_constant name-ptr)
                (let* ((local-p (if (= entry 0) 0
                                  (if (> (nl_ent_n entry) 5)
                                      (= (nelisp_env_entry_slot_tag entry 5) 8) 0)))
                       (cell-ptr (if (= local-p 1)
                                     (if (= lex 0) 0
                                       (extern-call nelisp_frame_stack_find_kind frames-ptr name-ptr 0 0))
                                   (if (= lex 0)
                                       (extern-call nelisp_frame_stack_find_kind frames-ptr name-ptr 1 0)
                                     (extern-call nelisp_frame_stack_find frames-ptr name-ptr)))))
                  (if (= cell-ptr 0)
                      (nelisp_env_setv_alias_or_mirror
                       mirror-ptr frames-ptr name-ptr val-ptr 0 unbound-ptr 0 0)
                    (nelisp_env_setv_cell_hit cell-ptr val-ptr)))))))))))))))

    ;; nelisp_env_set_value
    ;;
    ;; Main entry: constant guard → frame check → mirror write.
    ;;
    ;; R11a CSE-hoist: bind `frame_stack_find' result once via `let'
    ;; (= let-rt frame slot) so both the miss-test `(= cell-ptr 0)' and
    ;; the hit-branch `cell-set-value' reuse the same i64 cell pointer.
    ;; Previous shape called `frame_stack_find' twice on the hit path
    ;; (= 2 FNV-1a hashes + 2 stack walks); hoisted shape pays 1.
    ;;
    ;; Arity 6 (even) ✓.
    ;; Execution paths:
    ;;   constant path: one extern-call (is_constant = 1), return 1.
    ;;   frame-miss path: two sequential extern-calls (is_constant=0,
    ;;     frame_stack_find=0), then delegate to mirror helper.
    ;;   frame-hit path: two sequential extern-calls (is_constant=0,
    ;;     frame_stack_find=non-zero bound via let-rt), then
    ;;     cell-set-value in helper consuming the bound cell-ptr.
    ;; In all paths the extern-calls are arg 0 of `=' resp. of the
    ;; let-binding value-form, consuming each result before the next
    ;; extern-call executes ✓.
    ;; Cold-load hardening (segfault fix, 2026-07): reproduced crash is
    ;; `nl_sf_setq' evaluating a `setq' deep inside a cold-loaded
    ;; `org-mode' activation body, passing a NAME-PTR whose 32-byte view
    ;; reads tag 7 (Cons) instead of 4/5 (Symbol/Str) into this function.
    ;; `nelisp_mirror_is_constant' / `nelisp_frame_stack_find' each guard
    ;; their own NAME-PTR argument now (`lisp/nelisp-cc-mirror-lookup-
    ;; entry.el', `lisp/nelisp-cc-frame-stack-find.el'), so both calls
    ;; below already return a sound "not found" instead of crashing --
    ;; but the fall-through miss path still writes to the mirror via
    ;; `nelisp_env_setv_mirror' -> `nelisp_mirror_set_value_or_insert' ->
    ;; (on miss) `nelisp_mirror_bucket_prepend', which does its OWN
    ;; independent `str-bytes-ptr'/`nelisp_fnv1a' read of NAME-PTR's
    ;; payload to build the new bucket key -- an equally-crashing
    ;; dereference this guard has not otherwise reached.  Check NAME-PTR
    ;; once, here, before any of that: an in-arena Sexp::Symbol /
    ;; Sexp::Str is required for `setq' to mean anything, so a malformed
    ;; NAME-PTR can only be memory corruption, never a legitimate
    ;; program.  Route it through the existing "setting-constant" error
    ;; sentinel (return 1) rather than attempting the write -- a signalled
    ;; error is the correct, already-handled outcome for an operation that
    ;; cannot soundly proceed, same spirit as the `wf_key_eq_depth' bounded-
    ;; miss precedent (commit 7aa3ed8b): never dereference a value that is
    ;; not provably what it claims to be.
    (defun nelisp_env_set_value_name_ok (name-ptr)
      ;; Doc 226 D9: a symbol object's WORD (class 110, kind 4 or 16) lives
      ;; in a symbol_block cell outside the chunks; its header is the check.
      (if (vw-is vectorlike name-ptr)
          (if (or (= (logand (heap-read-u64 (vw-addr vectorlike name-ptr) 0) 63) 4)
                  (= (logand (heap-read-u64 (vw-addr vectorlike name-ptr) 0) 63) 16)) 1 0)
      (if (= (extern-call nl_gc_in_arena name-ptr) 0)
          0
        (if (or (= (sexp-tag name-ptr) 4) (= (sexp-tag name-ptr) 16))
            1
          (if (or (= (sexp-tag name-ptr) 5)
                  (= (sexp-tag name-ptr) 14)) 1 0)))))
    (defun nelisp_env_set_value
        (mirror-ptr frames-ptr name-ptr val-ptr scratch-ptr _pad)
      (if (= (nelisp_env_set_value_name_ok name-ptr) 0)
          1
        (let* ((lex (extern-call nl_lex_walk frames-ptr name-ptr 0)))
          (if (> lex 0)
              (nelisp_env_setv_cell_hit lex val-ptr)
            (let* ((direct (if (= lex 0)
                           (extern-call nl_sym_set_w (- frames-ptr 32) name-ptr val-ptr)
                         1)))
              (if (= direct 0) 0
                (if (= direct 2) 1
                  (let* ((entry (extern-call nelisp_mirror_lookup_entry_owned mirror-ptr name-ptr)))
              (if (if (= entry 0) 0
                    (if (= (nl_so_p entry) 1)
                        (= (logand (sar (heap-read-u64 (vw-addr vectorlike entry) 0) 10) 3) 1)
                      (= (nl_val_tag (nl_ent_w entry 3)) 1)))
                  ;; set_internal (data.c) on a NOWRITE symbol: setting-constant.
                  (bf_setting_constant name-ptr)
                (let* ((local-p (if (= entry 0) 0
                                  (if (> (nl_ent_n entry) 5)
                                      (= (nelisp_env_entry_slot_tag entry 5) 8) 0)))
                       (cell-ptr (if (= local-p 1)
                                     (if (= lex 0) 0
                                       (extern-call nelisp_frame_stack_find_kind frames-ptr name-ptr 0 0))
                                   (if (= lex 0)
                                       (extern-call nelisp_frame_stack_find_kind frames-ptr name-ptr 1 0)
                                     (extern-call nelisp_frame_stack_find frames-ptr name-ptr)))))
                  (if (= cell-ptr 0)
                      ;; Frame miss: write to mirror.
                      (nelisp_env_setv_alias_or_mirror
                       mirror-ptr frames-ptr name-ptr val-ptr scratch-ptr 0 0 0)
                    ;; Frame hit: overwrite lexical cell (refcount-safe).
                    (nelisp_env_setv_cell_hit cell-ptr val-ptr)))))))))))))
  "AOT source for Wave a-2 `Env::set_value' body.

R11a (Doc 49 Wave 9): `let-rt' CSE hoist on the `frame_stack_find'
result.  Frame-hit path now pays 1 FNV-1a hash + 1 stack walk
instead of 2 (= second walk was the established repeat-on-hit
pattern, now obsoleted by the let-rt frame slot).  Semantics
bit-for-bit identical — both calls observed the same stack memory
and returned the same cell pointer.

Three-defun composition:
  `nelisp_env_set_value' — constant guard + let-bound frame check
    (6 args, even).  Sequential extern-calls in the non-constant
    path: `is_constant' (arg 0 of `='), then `frame_stack_find'
    (arg 0 of let-binding value-form); each result consumed before
    the next extern-call executes.
  `nelisp_env_setv_mirror' — mirror write (4 args, even); one
    extern-call into `nelisp_mirror_set_value_or_insert' ✓.
  `nelisp_env_setv_cell_hit' — cell overwrite (2 args, even);
    `cell-set-value' delegates to refcount-safe `nl_cell_set_value' ✓.

The SCRATCH-PTR arg carries the pre-built 11-slot scratch vector prepared
by the Rust thin wrapper (= `build_or_insert_scratch_vec(value, unbound,
Nil, Nil)' layout: slot 7 = value, slot 5 = symbol-entry tag-sym,
slot 8 = unbound_marker function cell).  `nelisp_mirror_set_value_or_insert'
reads slot 7 on both hit and miss paths.")

(provide 'nelisp-cc-env-set-value)

;;; nelisp-cc-env-set-value.el ends here
