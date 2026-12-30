;;; nelisp-cc-env-lookup-value.el --- Wave a-2: Env::lookup_value AOT .o  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton

;; This file is not part of GNU Emacs.

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Wave a-2 — `Env::lookup_value' body migrated to AOT elisp .o.
;; Replaces the 13-LOC Rust body in
;; `build-tool/src/eval/env_helpers.rs::Env::lookup_value'.
;;
;; Algorithm (= literal transcription of the Rust body):
;;
;;   1. Check frame stack first (innermost lexical binding wins):
;;      `nelisp_frame_stack_find(frames-ptr, name-ptr)' → i64 cell-ptr.
;;      If non-zero (= frame hit): extract value via `nl_cell_get_value'
;;      (= refcount-safe `c.value.clone()'), write to out-ptr, return 0.
;;
;;   2. Check mirror entry existence via `nelisp_mirror_lookup_entry'.
;;      If miss (= 0), return 1 (= unbound-var sentinel).
;;
;;   3. On a nonalias mirror hit, clone slot 0 directly. On a genuine
;;      slot-4 alias, authenticate the Env/table/entry tags, resolve the
;;      bounded chain, recheck the requested frame class for the terminal
;;      symbol, then read its frame or mirror value. Legacy four-slot
;;      entries retain the nonalias path.
;;
;; *** Critical fix vs Wave a ***
;; Wave a used `(cell-value cell-ptr out-ptr)' — a raw 32-byte SIMD
;; copy WITHOUT incrementing refcounts.  This caused double-free /
;; SIGABRT when the lexical cell was later mutated (old value dropped,
;; caller still held the raw-copied Rc pointer → use-after-free).
;; This wave uses `(extern-call nl_cell_get_value cell-ptr out-ptr)'
;; which calls the Rust `nl_cell_get_value' helper that does
;; `c.value.clone()' — correct refcount increment.
;;
;; Signature:
;;   (nelisp_env_lookup_value MIRROR-PTR FRAMES-PTR NAME-PTR OUT-PTR)
;;     MIRROR-PTR  : *const Sexp — Env::globals_record.
;;     FRAMES-PTR  : *const Sexp — Env::frames_record.
;;     NAME-PTR    : *const Sexp — Sexp::Symbol name to look up.
;;     OUT-PTR     : *mut Sexp   — 32-byte caller-owned result slot.
;;   Returns: i64.  0 = found (value written to *out-ptr),
;;                  1 = unbound (out-ptr unchanged).
;;
;; ABI:
;;   All defun arities are even (2 or 4) — rsp ≡ 0 mod 16 at body ✓.
;;   Each defun has at most one extern-call in any execution path.
;;
;; ABI deps:
;;   nelisp_frame_stack_find      — lexical frame walk (0 = miss)
;;   nl_cell_get_value            — refcount-safe cell value clone (Rust)
;;   nelisp_mirror_lookup_entry   — mirror hit/miss check (0 = miss)
;;   nelisp_mirror_lookup_value   — retained mirror value helper

;;; Code:

(defconst nelisp-cc-env-lookup-value--source
  '(seq
    ;; nelisp_env_lkv_mirror
    ;;
    ;; Mirror path (called on frame miss): check entry existence then
    ;; fill out-ptr with value Sexp.  Returns 1 if unbound, 0 if found.
    ;;
    ;; R11a CSE-hoist: bind the entry pointer once via `let' (= let-rt
    ;; frame slot) and read slot 0 directly via `record-slot-ref' on
    ;; the hit path — bypassing the `nelisp_mirror_lookup_value'
    ;; wrapper (which would re-hash).  2 hashes → 1 per call on hit;
    ;; semantics identical (= `record-slot-ref' uses the same refcount-
    ;; safe `nl_sexp_clone_into' as the wrapper).
    ;; Box migration: the Sexp tag of record slot K of REC, read from the
    ;; slot's own tagged WORD.  `(sexp-tag (record-slot-ref-ptr REC K))'
    ;; gives the same answer but materialises a fresh 32-byte box whenever
    ;; the slot holds an immediate (nil, t, a fixnum) -- and the symbol-entry
    ;; slots 4 (alias target) and 5 (buffer-local redirect) are nil for
    ;; almost every variable.  Tags: 0 nil, 1 t, 2 fixnum, else the box's tag.
    (defun nelisp_env_entry_slot_tag (rec k)
      ;; Keep this small tagged-slot accessor eligible for the general source
      ;; inliner.  Nil metadata is the common case, so classify it first.
      ;; A symbol object answers slots 4 and 5 from its redirect, as GNU
      ;; switches on sym->u.s.redirect: an alias holds its target (a symbol)
      ;; in the value cell, a LOCALIZED variable its redirect vector (8).
      (if (if (= (nl_so_p rec) 1) (if (= k 4) 1 (= k 5)) 0)
          (let* ((r (logand (sar (heap-read-u64 (vw-addr vectorlike rec) 0) 8) 3)))
            (if (= k 4)
                (if (= r 1) (nl_val_tag (heap-read-u64 (vw-addr vectorlike rec) 16)) 0)
              (if (= r 2) 8 0)))
        (let* ((w (nl_ent_w rec k)))
          (if (vw-is nil w) 0
            (if (vw-is heap w)
                (sexp-tag w)
              (if (vw-is fixnum w) 2 1))))))

    (defun nelisp_env_alias_slot_candidate (entry-ptr _pad)
      ;; Allocation-free classification for ordinary value reads/writes.
      ;; 0=real alias, 1=malformed, 3=nonalias or legacy four-slot entry.
      ;; A symbol object is an alias exactly when its redirect says so
      ;; (VARALIAS, data.c:1619), and then its target is a symbol.
      (if (= (nl_so_p entry-ptr) 1)
          (if (= (logand (sar (heap-read-u64 (vw-addr vectorlike entry-ptr) 0) 8) 3) 1) 0 3)
        (if (= (nl_ent_p entry-ptr) 0)
            1
          (if (<= (nl_ent_n entry-ptr) 4)
              3
            (let ((tg (nelisp_env_entry_slot_tag entry-ptr 4)))
              (if (= tg 0) 3
                (if (or (= tg 4) (= tg 16)) 0 1)))))))

    (defun nelisp_env_alias_canonicalize
        (mirror-ptr entry-ptr name-ptr result-address-ptr)
      ;; RESULT-ADDRESS-PTR is raw u64 storage. Status 3 is the fast path:
      ;; no alias slot, including a legacy four-slot symbol-entry. On a real
      ;; alias, authenticate record tags against fixed names before invoking
      ;; the shared borrowed resolver. No Sexp clone escapes this helper.
      (ptr-write-u64 result-address-ptr 0 name-ptr)
      (if (= (nl_ent_p entry-ptr) 0)
          1
        (if (<= (nl_ent_n entry-ptr) 4)
            3
          (let ((target-tag (nelisp_env_entry_slot_tag entry-ptr 4)))
            (if (= target-tag 0)
                3
              (if (and (/= target-tag 4) (/= target-tag 16))
                  1
                ;; Authenticate borrowed WORD tags without transport boxes.
                (if (and (= (sexp-tag mirror-ptr) 12)
                         (> (record-slot-count mirror-ptr) 0)
                         (= (nl_sp_eq_lit (nl_record_type_word mirror-ptr) 10
                                         7290607012774962542 30318) 1))
                    (let ((table (nl_record_slot_word mirror-ptr 0)))
                      (if (and (= (nl_val_tag table) 12)
                               (= (nl_sp_eq_lit (nl_record_type_word table) 15
                                               8314040931539181926 28548142445374824) 1)
                               (or (= (nl_so_p entry-ptr) 1)
                                   (= (nl_sp_eq_lit (nl_record_type_word entry-ptr) 12
                                                   7290602597431212403 2037544046) 1)))
                          (let ((terminal (extern-call nl_pa_terminal
                                           mirror-ptr entry-ptr name-ptr 0)))
                            (if (= terminal 0)
                                (let ((tag (heap-read-u64 (data-addr nl_exit_values) 0)))
                                  (if (and (vw-is view tag) (> tag 4095)
                                           (= (sexp-name-eq tag "cyclic-variable-indirection") 1))
                                      2 1))
                              (seq (ptr-write-u64 result-address-ptr 0 terminal) 0)))
                        1))
                  1)))))))

    (defun nelisp_env_variable_canonicalize
        (mirror-ptr frames-ptr entry-ptr name-ptr address _pad)
      ;; Alias resolution precedes the buffer-local redirect. Slot 5, when
      ;; present, is [CURRENT-BUFFER-SYMBOL ((BUFFER . CELL-SYMBOL) ...)].
      ;; Only borrowed object access occurs here; Lisp owns registration.
      (let ((status (nelisp_env_alias_canonicalize
                     mirror-ptr entry-ptr name-ptr address)))
        (if (or (= status 0) (= status 3))
            (let* ((canonical (heap-read-u64 address 0))
                   (entry (extern-call nelisp_mirror_lookup_entry mirror-ptr canonical)))
              ;; Only a Vector slot 5 is a redirect; test its WORD first so
              ;; the usual nil slot is not boxed just to be rejected.
              (if (and (/= entry 0) (> (nl_ent_n entry) 5)
                       (= (nelisp_env_entry_slot_tag entry 5) 8))
                  (let ((redirect (nl_ent_w entry 5)))
                    (if (and (= (sexp-tag redirect) 8) (>= (vector-len redirect) 2))
                        (let ((buffer (if (= frames-ptr 0)
                                          ;; Mirror-only callers (notably
                                          ;; unlet) have no frame record.
                                          (nelisp_env_lkv_mirror_w
                                           mirror-ptr (nl_vector_slot_word redirect 0) 0 0)
                                        ;; The buffer symbol is special, so no lexical
                                        ;; frame can bind it: where dynamic bindings are
                                        ;; shallow, read its value cell and skip the
                                        ;; frame walk.
                                        (if (= (extern-call nl_sym_direct_env_p
                                                            (- frames-ptr 32)) 1)
                                            (extern-call nl_sym_find_value_w (- frames-ptr 32)
                                                         (nl_vector_slot_word redirect 0) 0)
                                          (nelisp_env_lookup_value_w
                                           mirror-ptr frames-ptr
                                           (nl_vector_slot_word redirect 0) 0))))
                              (locals (nl_vector_slot_word redirect 1)) (found 0))
                          (if (and (/= buffer (vw-exit)) (/= buffer (vw-decline)))
                              (while (and (= (sexp-tag locals) 7) (= found 0))
                                (let* ((pair (nl_cons_car_word locals))
                                       (key (nl_cons_car_word pair)))
                                  (if (and (= (nl_val_tag key) (nl_val_tag buffer))
                                           (= (nl_word_payload key) (nl_word_payload buffer)))
                                      (seq (ptr-write-u64 address 0 (nl_cons_cdr_ptr pair))
                                           (setq found 1))
                                    (setq locals (nl_cons_cdr_ptr locals))))) 0)
                          0) 0)) 0)
              0)
          status)))

    ;; Doc 215 word ABI: the value WORD, 2 when NAME is not found (the
    ;; legacy rc 1 without a stash), or 0 with the signal stashed.
    ;; Alias and buffer-local resolution return borrowed names. The terminal
    ;; frame cell or mirror slot supplies the result WORD directly.
    (defun nelisp_env_lkv_mirror_with_frames_w
        (mirror-ptr frames-ptr name-ptr known-entry frame-mode _pad1 _pad2 _pad3)
      ;; Callers that already classified the redirect pass the same entry.
      (let ((entry (if (= known-entry 0)
                       (extern-call nelisp_mirror_lookup_entry mirror-ptr name-ptr)
                     known-entry)))
        (if (= entry 0) (vw-decline)
          (let ((candidate (nelisp_env_alias_slot_candidate entry 0)))
          (if (and (= candidate 3)
                   (if (> (nl_ent_n entry) 5)
                       (= (nelisp_env_entry_slot_tag entry 5) 0) 1))
              (nl_ent_w entry 0)
            (let ((fast (extern-call nl_pa_alias_read_w mirror-ptr frames-ptr entry
                                     (= candidate 0))))
            (if (/= fast 6) fast
            (let* ((address (alloc-bytes 8 8))
                   (status (nelisp_env_variable_canonicalize
                            mirror-ptr frames-ptr entry name-ptr address 0)))
              (if (= status 0)
                  (let* ((canonical (heap-read-u64 address 0))
                         (cell (if (= frames-ptr 0) 0
                                 (extern-call nelisp_frame_stack_find_kind
                                              frames-ptr canonical 1 0))))
                    (if (= cell 0)
                        (let ((terminal (extern-call nelisp_mirror_lookup_entry
                                                     mirror-ptr canonical)))
                          (if (= terminal 0) (vw-decline) (nl_ent_w terminal 0)))
                      (extern-call nl_cell_get_value_w cell 0)))
                (nl_abi_miss status 0))))))))))

    ;; Status/WORD form. Do not route a value through a v1 WORD sentinel.
    ;; Canonicalization's ADDRESS contains metadata (a terminal symbol), not
    ;; a Lisp result. The frame/mirror value itself is published only at OUTW.
    (defun nelisp_env_lkv_mirror_with_frames_s
        (mirror-ptr frames-ptr name-ptr known-entry frame-mode _pad1 _pad2 outw)
      (let* ((entry (if (= known-entry 0)
                        (extern-call nelisp_mirror_lookup_entry mirror-ptr name-ptr)
                      known-entry)))
        (if (= entry 0) 2
          (if (and (= (nelisp_env_alias_slot_candidate entry 0) 3)
                   (if (> (nl_ent_n entry) 5)
                       (= (nelisp_env_entry_slot_tag entry 5) 0) 1))
              (seq (ptr-write-u64 outw 0 (nl_ent_w entry 0)) 0)
            (let* ((address (frame-alloc-or-heap 8))
                   (rc (nelisp_env_variable_canonicalize
                        mirror-ptr frames-ptr entry name-ptr address 0)))
              (if (/= rc 0)
                  (if (/= (ptr-read-u64 268435472 0) 0) 1 2)
                (let* ((canonical (ptr-read-u64 address 0))
                       (cell (if (= frames-ptr 0) 0
                               (extern-call nelisp_frame_stack_find_kind
                                            frames-ptr canonical 1 0))))
                  (if (/= cell 0)
                      (seq (ptr-write-u64 outw 0 (extern-call nl_cell_get_value_w cell 0)) 0)
                    (let* ((terminal (extern-call nelisp_mirror_lookup_entry
                                                  mirror-ptr canonical)))
                      (if (= terminal 0) 2
                        (seq (ptr-write-u64 outw 0 (nl_ent_w terminal 0)) 0)))))))))))

    ;; (rc, OUT) form: the status body writes the caller's OUT directly
    ;; (rc 1 on a miss or a stashed signal, as before).
    (defun nelisp_env_lkv_mirror_with_frames
        (mirror-ptr frames-ptr name-ptr out-ptr frame-mode _pad _pad2 _pad3)
      (nelisp_env_lkv_mirror_with_frames_rc
       mirror-ptr frames-ptr name-ptr out-ptr frame-mode 0 0 0))

    ;; Legacy status/OUT body for existing C-ABI consumers. The WORD entry
    ;; above reads the terminal value directly and does not call this body.
    (defun nelisp_env_lkv_mirror_with_frames_rc
        (mirror-ptr frames-ptr name-ptr out-ptr frame-mode _pad _pad2 _pad3)
      (let ((entry (extern-call nelisp_mirror_lookup_entry mirror-ptr name-ptr)))
        (if (= entry 0) 1
          (if (and (= (nelisp_env_alias_slot_candidate entry 0) 3)
                   (if (> (nl_ent_n entry) 5)
                       (= (nelisp_env_entry_slot_tag entry 5) 0) 1))
              (seq (extern-call nl_sexp_clone_into (nl_ent_w entry 0) out-ptr) 0)
          (let ((address (alloc-bytes 8 8)) (status 1))
            (setq status (nelisp_env_variable_canonicalize
                          mirror-ptr frames-ptr entry name-ptr address 0))
            (if (= status 0)
                (let* ((canonical (heap-read-u64 address 0))
                       (cell (if (= frames-ptr 0) 0
                               (extern-call nelisp_frame_stack_find_kind
                                            frames-ptr canonical 1 0))))
                  (if (= cell 0)
                      (let ((terminal (extern-call nelisp_mirror_lookup_entry mirror-ptr canonical)))
                        (if (= terminal 0) (setq status 1)
                          (setq status (seq (extern-call nl_sexp_clone_into
                                                         (nl_ent_w terminal 0) out-ptr)
                                            0))))
                    (setq status (extern-call nl_cell_get_value cell out-ptr)))) 0)
            (dealloc-bytes address 8 8) status)))))

    ;; Preserve the established four-argument global-mirror ABI. It cannot
    ;; inspect frames, so frame-aware callers use the eight-argument entry.
    (defun nelisp_env_lkv_mirror_w (mirror-ptr name-ptr _pad _pad1)
      (nelisp_env_lkv_mirror_with_frames_w mirror-ptr 0 name-ptr 0 0 0 0 0))
    (defun nelisp_env_lkv_mirror (mirror-ptr name-ptr out-ptr _pad)
      (nelisp_env_lkv_mirror_with_frames_rc mirror-ptr 0 name-ptr out-ptr 0 0 0 0))

    ;; nelisp_env_lookup_value
    ;;
    ;; Main entry: check frame stack first (lexical scoping), then fall
    ;; through to the mirror (global scope).
    ;;
    ;; R11a CSE-hoist: bind `frame_stack_find' result once via `let' so
    ;; both the miss-test `(= cell-ptr 0)' and the hit-path
    ;; `nl_cell_get_value' reuse the same i64 cell pointer.  Previous
    ;; shape called `frame_stack_find' twice (once for the if-test,
    ;; once for the cell-hit dispatch).  On frame-hit: 1 hash instead
    ;; of 2.  On frame-miss + mirror-hit: 2 hashes instead of 3.
    (defun nelisp_env_lookup_value (mirror-ptr frames-ptr name-ptr out-ptr)
      (nl_abi_lookup_to_rc
       (nelisp_env_lookup_value_w mirror-ptr frames-ptr name-ptr 0) out-ptr))

    ;; Doc 215 word ABI: the value WORD, 2 when not found, 0 on a signal.
    (defun nelisp_env_lookup_value_w (mirror-ptr frames-ptr name-ptr _pad)
      ;; A lexical binding is found first, whatever the entry says (a buffer-local
      ;; flag does not shadow it, see below): GNU's Fassq over the lexical
      ;; environment returns before the symbol's value cell is read.  LEX is the
      ;; value, 0 for no lexical binding, -1 for a shape the loop leaves to the
      ;; general code.
      (let* ((lex (extern-call nl_lex_walk frames-ptr name-ptr 2)))
        (if (if (= lex 0) 0 (if (= lex -1) 0 1))
            lex
         (if (= lex 0)
             ;; No lexical binding: the symbol's value (GNU find_symbol_value).
             (extern-call nl_sym_find_value_w (- frames-ptr 32) name-ptr 0)
          (let* ((entry (extern-call nelisp_mirror_lookup_entry_owned mirror-ptr name-ptr))
                 (local-p (if (= entry 0) 0
                            (if (> (nl_ent_n entry) 5)
                                (= (nelisp_env_entry_slot_tag entry 5) 8) 0)))
                 ;; Lexical cells shadow locals. A default dynamic binding does
                 ;; not shadow an existing local cell in another buffer.
                 (cell-ptr (if (= local-p 1)
                               (if (= lex 0) 0
                                 (extern-call nelisp_frame_stack_find_kind frames-ptr name-ptr 0 0))
                             (if (= lex 0)
                                 (extern-call nelisp_frame_stack_find_kind frames-ptr name-ptr 1 1)
                               (extern-call nelisp_frame_stack_find frames-ptr name-ptr)))))
            (if (= cell-ptr 0)
                ;; Frame miss: check mirror.
                (nelisp_env_lkv_mirror_with_frames_w
                 mirror-ptr frames-ptr name-ptr entry 0 0 0 0)
              ;; Frame hit: the cell's value WORD itself (Doc 215: a WORD may be
              ;; the object's own box; no private box, no clone).
              (extern-call nl_cell_get_value_w cell-ptr 0)))))))
    (defun nelisp_env_lookup_value_s (mirror-ptr frames-ptr name-ptr outw)
      (let* ((rc (extern-call nl_lex_walk_s frames-ptr name-ptr 2 outw)))
        (if (= rc 0) 0
          (if (= rc 2)
              (extern-call nl_sym_find_value_s (- frames-ptr 32) name-ptr outw)
            (let* ((entry (extern-call nelisp_mirror_lookup_entry_owned mirror-ptr name-ptr))
                   (local-p (if (= entry 0) 0
                              (if (> (nl_ent_n entry) 5)
                                  (= (nelisp_env_entry_slot_tag entry 5) 8) 0)))
                   (cell (if (= local-p 1)
                             (extern-call nelisp_frame_stack_find_kind frames-ptr name-ptr 0 0)
                           (extern-call nelisp_frame_stack_find frames-ptr name-ptr))))
              (if (/= cell 0)
                  (seq (ptr-write-u64 outw 0 (extern-call nl_cell_get_value_w cell 0)) 0)
                (nelisp_env_lkv_mirror_with_frames_s
                 mirror-ptr frames-ptr name-ptr entry 0 0 0 outw)))))))
    )
  "AOT source for Wave a-2 `Env::lookup_value' body.

R11a (Doc 49 Wave 9): two-tier `let-rt' CSE hoist:
  1. `nelisp_env_lookup_value' binds the `frame_stack_find' result
     once; the miss-test and the cell-hit `nl_cell_get_value' share
     the same i64 pointer (= 2 hashes → 1 on frame-hit path).
  2. `nelisp_env_lkv_mirror' binds the `mirror_lookup_entry' result
     once and reads slot 0 directly via `record-slot-ref' (= bypasses
     the `nelisp_mirror_lookup_value' wrapper, 2 hashes → 1 on
     mirror-hit).  `record-slot-ref' delegates to `nl_sexp_clone_into'
     for the same refcount-safe clone semantics as the wrapper.

The previous CPS `nelisp_env_lkv_cell_hit' helper was inlined since
the only call site now consumes a let-bound cell pointer that's
already on the stack — no need for a separate hop.

Critical fix vs Wave a (retained): `cell-value' (raw SIMD copy) is
still replaced by `(extern-call nl_cell_get_value ...)' which calls
`c.value.clone()' on the Rust side — refcount-safe, eliminates the
double-free SIGABRT.")

(provide 'nelisp-cc-env-lookup-value)

;;; nelisp-cc-env-lookup-value.el ends here
