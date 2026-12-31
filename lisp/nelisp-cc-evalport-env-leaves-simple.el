;;; nelisp-cc-evalport-env-leaves-simple.el --- AOT env-leaf simple ctx-accessors  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton

;; This file is not part of GNU Emacs.

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Doc 135 Stage 135.C — SIMPLE env-leaf ctx-accessors.
;;
;; Originally lowered from packages/nelisp-sys/eval-port/env-leaves-simple.nl via
;; `nelisp-sys-backend-lower-module' targeting x86_64-unknown-linux-gnu.
;; The executable lookup below additionally checks the context's unbound marker.
;;
;; Exports 1 C-ABI symbol deleted by commit fa8932eb:
;;   nl_env_lookup_val(name_ptr, env, out) -> i64
;;
;; NOTE: nl_env_set_value is provided by evalport-env-leaves-bind.o
;; (the 3-arg FIXED version) to avoid duplicate symbol collision.
;;
;; NOTE: nl_env_pop_frame moved OUT to `nelisp-standalone--shim-source' in
;; scripts/nelisp-standalone-build.el (standalone-eval-test link fix,
;; 2026-09-17): its only caller anywhere in the tree,
;; `nelisp_eval_call_root_done', lives in that shared shim source, which the
;; smaller `standalone-eval-test' manifest links but this unit's own
;; "env-leaves-simple.o" entry (reader-only, via
;; `nelisp-standalone--reader-real-sf-manifest') does not reach.  Moving
;; rather than duplicating keeps the reader link (which already resolved
;; `nl_env_pop_frame' from here) at exactly one definition of the symbol,
;; now supplied by shim.o for both builds instead of by this unit for the
;; reader alone.  See that build script's own comment at the new definition
;; for the full reasoning.
;;
;; Linux-x86_64 only — same `:requires-arch x86_64' gate as sibling
;; eval-port entries that use `alloc-bytes' / extern-call ABI.

;;; Code:

(defconst nelisp-cc-evalport-env-leaves-simple--source
  (let ((source
         '(seq
    (defun nl_env_lookup_val (name_ptr env out)
      (nl_abi_lookup_to_rc (nl_env_lookup_val_w name_ptr env 0) out))
    ;; Doc 215 word ABI: the value WORD; 2 when NAME is unbound (not found,
    ;; or an entry holding only the env+64 unbound marker); 0 on a signal.
    (defun nl_env_lookup_val_w (name_ptr env _pad)
      (let* ((outw (frame-alloc-or-heap 8 :word))
             (rc (nl_env_lookup_val_s name_ptr env outw)))
        (if (= rc 0) (ptr-read-u64 outw 0) (if (= rc 1) (vw-exit) (vw-decline)))))
    ;; 0 publishes a WORD, 1 is an exit, 2 is an unbound lookup.
    (defun nl_env_lookup_val_s (name_ptr env outw)
      ;; GNU eval_sub of a symbol: Fassq over the lexical environment, then the
      ;; symbol's value.  R is the lexical value, 0 for no lexical binding, -1 for
      ;; a shape the loop leaves to the general code.
      (let* ((first -1) (skip 0))
        (seq
         ;; Probe only the newest lexical frame. A miss or any declaration,
         ;; legacy shape, or pair-backed Cell retains the full lookup below.
         (if (vw-is vectorlike name_ptr)
             (let* ((rec (ptr-read-u64 env 40))
                    (depth (vw-fixnum-sar (ptr-read-u64 rec 24)))
                    (backing (ptr-read-u64 rec 16)))
               (if (if (> depth 0) (vw-is vectorlike backing) 0)
                   (let* ((frame (ptr-read-u64 (+ backing (vw-off vectorlike 8)) (* (- depth 1) 8))))
                     (if (vw-is vectorlike frame)
                         (let* ((hdr (ptr-read-u64 (vw-addr vectorlike frame) 0)))
                           (if (if (= (logand hdr 63) 12)
                                   (if (>= hdr 512) (vw-is immediate (ptr-read-u64 frame (vw-off vectorlike 24))) 1)
                                 0)
                               (let* ((cur (ptr-read-u64 frame (vw-off vectorlike 16))) (st 1))
                                 (while (vw-is cons cur)
                                   (let* ((pair (ptr-read-u64 (vw-addr cons cur) 0)))
                                     (seq
                                      (setq cur (ptr-read-u64 cur (vw-off cons 8)))
                                      (if (vw-is cons pair)
                                          (let* ((key (ptr-read-u64 (vw-addr cons pair) 0)))
                                            (if (= key name_ptr)
                                                (let* ((v (ptr-read-u64 pair (vw-off cons 8))))
                                                  (seq
                                                   (setq st 2)
                                                   (setq cur (vw-nil))
                                                   (setq first
                                                         (if (vw-is immediate v) v
                                                           (if (vw-is cons v) v
                                                             (if (vw-is vectorlike v)
                                                                 (let* ((vh (ptr-read-u64 (vw-addr vectorlike v) 0)))
                                                                   (if (= (logand vh 63) 11)
                                                                       (if (= (logand vh 256) 0)
                                                                           (ptr-read-u64 v (vw-off vectorlike 8)) -1)
                                                                     v))
                                                               -1))))))
                                              (if (vw-is vectorlike key) 0 (seq (setq st 2) (setq cur (vw-nil))))))
                                        0))))
                                 ;; interp2: the newest frame ended properly with no
                                 ;; binding of NAME and is no scope boundary (slot 2 of a
                                 ;; frame with one is nil unless it marks one): the
                                 ;; general walk starts below it.
                                 (if (if (= st 1)
                                         (if (vw-is nil cur)
                                             (if (>= hdr 768) (= (ptr-read-u64 frame (vw-off vectorlike 32)) (vw-nil)) 1)
                                           0)
                                       0)
                                     (setq skip 1)
                                   0))
                             0))
                       0))
                 0))
           0)
         (if (/= first -1)
             (seq (ptr-write-u64 outw 0 first) 0)
           (let* ((rc (extern-call nl_lex_walk_s (+ env 32) name_ptr
                                   (if (= skip 1) 6 2) outw)))
             (if (= rc 3)
                 (nl_env_lookup_val_done_s
                  (nelisp_env_lookup_value_s (+ env 0) (+ env 32) name_ptr outw)
                  env outw)
               (if (= rc 2)
                   (let* ((g (extern-call nl_gv_fast_s env name_ptr outw)))
                     (if (= g 3)
                         (nl_env_lookup_val_done_s
                          (extern-call nl_sym_find_value_s env name_ptr outw) env outw)
                       g))
                 rc)))))))
    (defun nl_env_lookup_val_done_s (rc env outw)
      (if (/= rc 0) rc
        (let* ((w (ptr-read-u64 outw 0)))
          (if (if (vw-tiny w) 0
                (let* ((tag (logand w 7)))
                  (if (= tag 0) 1
                    (if (= tag (vw-tag vectorlike))
                        (= (logand (ptr-read-u64 (vw-addr vectorlike w) 0) 63) 16) 0))))
              (if (= (extern-call nl_uninterned_symbol_equal w (+ env 64)) 1) 2 0)
            0))))
    ;; W is the looked-up value WORD (or 0 / 2 from the lookup); answers 2
    ;; when it is the env+64 unbound marker.
    (defun nl_env_lookup_val_done_w (w env _pad _pad1)
      ;; Only an uninterned symbol can be the marker. Direct words for
      ;; other values already have the type available without a view.
      (if (if (vw-tiny w) 0
            (let* ((tag (logand w 7)))
              (if (= tag 0) 1
                (if (= tag (vw-tag vectorlike))
                    (= (logand (ptr-read-u64 (vw-addr vectorlike w) 0) 63) 16) 0))))
          (if (= (extern-call nl_uninterned_symbol_equal w (+ env 64)) 1) (vw-decline) w)
        w))
    ;; An entry can exist solely for its function cell.  Its value is still
    ;; unbound; never expose that internal marker as a successful lookup.
    ;; Consume the lookup result as a helper argument so it cannot be lost
    ;; across a native call.  Preserve all other lookup failures unchanged.
    ;; Legacy (rc, OUT already holding the value) form of the check above.
    (defun nl_env_lookup_val_done (rc env out _pad)
      ;; OUT already contains the physical value. Check the unbound marker
      ;; in that view and leave all 32 bytes intact; there is no WORD result.
      (if (= rc 0)
          (if (= (extern-call nl_uninterned_symbol_equal out (+ env 64)) 1) 1 0)
        1)))))
    ;; The word entry consumes a direct lexical hit without allocating an
    ;; output slot or converting the status. The shared lookup tail still
    ;; uses the same status ABI for older frames and globals.
    (let (word status)
      (dolist (form (cdr source))
        (when (eq (cadr form) 'nl_env_lookup_val_w) (setq word form))
        (when (eq (cadr form) 'nl_env_lookup_val_s) (setq status form)))
      (let* ((body (copy-tree (nth 3 status)))
             (result (car (last (nth 2 body))))
             (fallback (nth 3 result)))
        (setcar (nthcdr 2 result) 'first)
        (setcar (nthcdr 3 result)
                `(let* ((outw (frame-alloc-or-heap 8 :word))
                        (rc ,fallback))
                   (if (= rc 0) (ptr-read-u64 outw 0) (if (= rc 1) (vw-exit) (vw-decline)))))
        (setcar (nthcdr 3 word) body)))
    source)
  "Doc 135 Stage 135.C AOT source for simple env-leaf ctx-accessors.

One public entry and a lookup-result helper in a `(seq DEFUN ...)' manifest.

Lowered from packages/nelisp-sys/eval-port/env-leaves-simple.nl.
nl_env_set_value omitted (provided by evalport-env-leaves-bind.o).
nl_env_pop_frame moved to `nelisp-standalone--shim-source' (see NOTE above).

Exports: nl_env_lookup_val.
Net Rust delta: zero.  Resolves 1 undefined symbol.")

(provide 'nelisp-cc-evalport-env-leaves-simple)

;;; nelisp-cc-evalport-env-leaves-simple.el ends here
