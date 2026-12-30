;;; nelisp-cc-frame-ensure-capacity.el --- Doc 111 §111.E #20 ensure_capacity  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton

;; This file is not part of GNU Emacs.

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Doc 111 §111.E Group E helper #20 — `frame_stack_ensure_capacity'.
;; Doc 115 §115.1 — full pure-elisp implementation of the lexframe-
;; stack capacity-doubling grow.  Replaces the prior Rust shim
;; `nl_frame_stack_ensure_capacity' (= deleted from
;; `build-tool/src/eval/env_lexframe_aot_shims.rs').
;;
;; Algorithm (= literal transcription of the Rust impl):
;;
;;   1. Read current backing capacity via `vector-len' on slot 0 of
;;      the frames-record.
;;   2. If cap >= needed → no-op fast path, return cap.
;;   3. Else compute new-cap = max(cap, 1) doubled until >= needed.
;;   4. Allocate a fresh `NlVector' of capacity new-cap via the new
;;      §115.1 `vector-make' grammar op (= `nl_alloc_vector' +
;;      `Sexp::Vector' tag write), into the caller-provided
;;      scratch-slot.
;;   5. Copy elements [0, depth) from the old backing into the new
;;      vector via `vector-slot-set' + `vector-ref-ptr' (= refcount-
;;      aware via the underlying `nl_vector_set_slot' /
;;      `nl_sexp_clone_into' helpers).
;;   6. Install the new vector into frames-record slot 0 via
;;      refcount-aware `record-slot-set'.
;;   7. Return new-cap.
;;
;; The two loops (compute-new-cap and copy-elem) are iterative.  Deep frame
;; stacks must not burn native call stack while growing their backing vector.
;;
;; Signature change: the function now takes a `scratch-slot' 3rd
;; parameter (= caller-owned `*mut Sexp' initialised to `Sexp::Nil')
;; to hold the new Sexp::Vector before installing it into slots[0].
;; The safe Rust wrapper in `build-tool/src/lib.rs' allocates this
;; slot on the call stack and passes its pointer, so the probe tests
;; continue to call with the original 2-arg signature.
;;
;; ABI deps satisfied:
;;   §111.B  `record-slot-ref-ptr' — slot 0 / slot 1 pointer.
;;   §111.B  `record-slot-set'     — refcount-safe slot 0 install.
;;   §111.C  `vector-len'          — current backing capacity.
;;   §111.C  `vector-ref-ptr'      — element pointer for copy loop.
;;   §111.E  `vector-slot-set'     — refcount-safe slot overwrite.
;;   §115.1  `vector-make'         — fresh `NlVector' allocator.
;;   §100    `sexp-int-unwrap'     — i64 payload read for depth.

;;; Code:

(defconst nelisp-cc-frame-ensure-capacity--source
  '(seq
    (defun nelisp_frame_stack_ensure_capacity_compute_cap (c n)
      ;; Capacity-doubling helper.  Returns the smallest power-of-two
      ;; multiple of c that is >= n.  c is assumed >= 1.
      ;;
      ;; Mirrors Rust:
      ;;   while new_cap < needed { new_cap *= 2; }
      (let* ((cap c))
        (seq
         (while (< cap n)
           (setq cap (* cap 2)))
         cap)))
    (defun nelisp_frame_stack_ensure_capacity_copy_w (src target i n)
      ;; Element-by-element copy from src vector (= `*const Sexp'
      ;; pointing at the OLD `Sexp::Vector') into dst vector (= `*mut
      ;; Sexp' pointing at the NEW `Sexp::Vector' in the scratch
      ;; slot). Indices [i, n). Return the destination vector WORD for
      ;; installation into the frames record; TARGET is an existing vector.
      ;;
      ;; `vector-slot-set' delegates to `nl_vector_set_slot' which is
      ;; refcount-aware (= clones the source Sexp into the dst slot,
      ;; bumping refcount on box-tagged variants).  When the OLD
      ;; backing is dropped at step 6 (= `record-slot-set'), those
      ;; refcounts drop back to the original count so no leak.  Doc
      ;; 115 §115.1 augments `--emit-vector-slot-set' to materialise
      ;; rax = 1 after the helper call so this `and' threading works
      ;; — matching the convention `record-slot-set' established in
      ;; §111.B.
      (let* ((k i))
        (seq
         (while (< k n)
           (seq
            (vector-slot-set target k (nl_vector_slot_word src k))
            (setq k (+ k 1))))
         target)))
    (defun nelisp_frame_stack_ensure_capacity_grow
        (frames-ptr scratch-slot new-cap _pad)
      ;; Allocate new vector of capacity new-cap into scratch-slot,
      ;; copy depth live elements over, install into slots[0], and
      ;; return new-cap.
      ;; _pad: unused — Doc 124.F-blocker fix.  Outer arity kept *even*
      ;; (= 4) so body-entry rsp ≡ 0 mod 16, which matches the static
      ;; rsp-alignment of the `vector-make' / `record-slot-set' emits.
      ;;
      ;; Order matters: copy must happen BEFORE `record-slot-set'
      ;; because (record-slot-ref-ptr frames-ptr 0) gives the slot
      ;; pointer — after install, that slot points at the new
      ;; vector, so we'd read from the new (empty Nil) backing
      ;; instead of the OLD one.
      (and (vector-make new-cap scratch-slot)
           (record-slot-set
            frames-ptr 0
            (nelisp_frame_stack_ensure_capacity_copy_w
             (nl_record_slot_word frames-ptr 0) scratch-slot 0
             (vw-fixnum-sar (nelisp_frame_slot_raw_word frames-ptr 1))))
           new-cap))
    (defun nelisp_frame_stack_ensure_capacity_initial (cap)
      ;; Initial c for compute_cap: max(cap, 1).  cap may be 0 on
      ;; freshly-bootstrapped Sexp::Nil-backed stacks, but the doubling
      ;; loop must start at 1 to actually grow.
      (if (< cap 1) 1 cap))
    (defun nelisp_frame_stack_ensure_capacity_bad_needed_msg (buf)
      (and (ptr-write-u8 buf 0 110)   ; n
           (ptr-write-u8 buf 1 101)   ; e
           (ptr-write-u8 buf 2 108)   ; l
           (ptr-write-u8 buf 3 105)   ; i
           (ptr-write-u8 buf 4 115)   ; s
           (ptr-write-u8 buf 5 112)   ; p
           (ptr-write-u8 buf 6 58)    ; :
           (ptr-write-u8 buf 7 32)    ; space
           (ptr-write-u8 buf 8 102)   ; f
           (ptr-write-u8 buf 9 114)   ; r
           (ptr-write-u8 buf 10 97)   ; a
           (ptr-write-u8 buf 11 109)  ; m
           (ptr-write-u8 buf 12 101)  ; e
           (ptr-write-u8 buf 13 45)   ; -
           (ptr-write-u8 buf 14 115)  ; s
           (ptr-write-u8 buf 15 116)  ; t
           (ptr-write-u8 buf 16 97)   ; a
           (ptr-write-u8 buf 17 99)   ; c
           (ptr-write-u8 buf 18 107)  ; k
           (ptr-write-u8 buf 19 32)   ; space
           (ptr-write-u8 buf 20 99)   ; c
           (ptr-write-u8 buf 21 111)  ; o
           (ptr-write-u8 buf 22 114)  ; r
           (ptr-write-u8 buf 23 114)  ; r
           (ptr-write-u8 buf 24 117)  ; u
           (ptr-write-u8 buf 25 112)  ; p
           (ptr-write-u8 buf 26 116)  ; t
           (ptr-write-u8 buf 27 32)   ; space
           (ptr-write-u8 buf 28 110)  ; n
           (ptr-write-u8 buf 29 101)  ; e
           (ptr-write-u8 buf 30 101)  ; e
           (ptr-write-u8 buf 31 100)  ; d
           (ptr-write-u8 buf 32 101)  ; e
           (ptr-write-u8 buf 33 100)  ; d
           (ptr-write-u8 buf 34 32)   ; space
           (ptr-write-u8 buf 35 62)   ; >
           (ptr-write-u8 buf 36 32)   ; space
           (ptr-write-u8 buf 37 50)   ; 2
           (ptr-write-u8 buf 38 94)   ; ^
           (ptr-write-u8 buf 39 51)   ; 3
           (ptr-write-u8 buf 40 50)   ; 2
           (ptr-write-u8 buf 41 10))) ; newline
    (defun nelisp_frame_stack_ensure_capacity_bad_needed (needed)
      (let* ((buf (alloc-bytes 42 1)))
        (seq
         (nelisp_frame_stack_ensure_capacity_bad_needed_msg buf)
         (nl_os_write_stderr buf 42)
         ;; Minimal native surface clauses 3/4: fatal OS process exit.
         ;; Exit code 87 = frame-stack capacity guard.  The per-target
         ;; helper terminates every task, including native library workers.
         (nl_os_exit_process 87))))
    (defun nelisp_frame_stack_ensure_capacity_unchecked (frames-ptr needed scratch-slot)
      ;; Private shared capacity body: callers establish the upper bound.
      ;; The generic entry below retains its fatal >2^32 guard; S4.2's
      ;; transient push establishes 0 <= depth < 2^20 before needed=depth+1.
      ;; Keep the original three-argument ABI and the four-argument, even-
      ;; arity grow call. Copy-before-install and SCRATCH ownership are unchanged.
      (if (< (vector-len (record-slot-ref-ptr frames-ptr 0)) needed)
            (nelisp_frame_stack_ensure_capacity_grow
             frames-ptr
             ;; A caller may pass 0 (the call path does, to allocate nothing per
             ;; push): the grow, which is rare, makes its own slot.
             (if (= scratch-slot 0) (alloc-bytes (vw-slot) 8) scratch-slot)
             (nelisp_frame_stack_ensure_capacity_compute_cap
              (nelisp_frame_stack_ensure_capacity_initial
               (vector-len (record-slot-ref-ptr frames-ptr 0)))
              needed)
             0) ; _pad — Doc 124.F-blocker even-arity fix
          (vector-len (record-slot-ref-ptr frames-ptr 0))))
    (defun nelisp_frame_stack_ensure_capacity (frames-ptr needed scratch-slot)
      ;; frames-ptr:   *const Sexp pointing at Env::frames_record (=
      ;;               Sexp::Record(`nelisp-lexframe-stack')).
      ;; needed:       i64 — required minimum capacity.
      ;; scratch-slot: *mut Sexp — caller-owned 32-byte slot
      ;;               initialised to Sexp::Nil; used to hold the
      ;;               fresh Sexp::Vector before installation.
      ;;
      ;; Returns: i64 — the resulting backing capacity after the call
      ;; (= current cap on the no-grow fast path, new-cap on grow).
      ;;
      ;; Caller's pre-condition: same as `nelisp_frame_stack_depth' —
      ;; frames-ptr.tag = Sexp::Record AND slots[0..1] are the
      ;; bootstrap-installed Sexp::Vector(BACKING) / Sexp::Int(DEPTH)
      ;; shape.  No tag-check here because the only legal frames-
      ;; record shape meets the precondition.
      (if (> needed 4294967296)
          (nelisp_frame_stack_ensure_capacity_bad_needed needed)
        (nelisp_frame_stack_ensure_capacity_unchecked frames-ptr needed scratch-slot))))
  "AOT source for Doc 111 §111.E #20 / Doc 115 §115.1
`frame_stack_ensure_capacity'.

Pure-elisp capacity-doubling grow.  Composes `record-slot-ref-ptr'
(§111.B), `record-slot-set' (§111.B), `vector-len' / `vector-ref-
ptr' / `vector-slot-set' (§111.C / §111.E), `vector-make' (§115.1
new), `sexp-int-unwrap' (§100), and iterative helper loops for
compute-new-cap doubling and copy-elem.

Replaces the 47 LOC Rust shim `nl_frame_stack_ensure_capacity'
which has been removed from `env_lexframe_aot_shims.rs'.")

(provide 'nelisp-cc-frame-ensure-capacity)

;;; nelisp-cc-frame-ensure-capacity.el ends here
