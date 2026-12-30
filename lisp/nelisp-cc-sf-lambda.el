;;; nelisp-cc-sf-lambda.el --- WORD-valued lambda construction -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Build (closure CAPTURED FORMALS BODY...) with WORD-valued producers.
;; ROOTS is a precise vector root: arguments, capture/tail, and symbol.
;; The compatible nl_sf_lambda entry publishes the result to its caller's OUT.

;;; Code:

(defconst nelisp-cc-sf-lambda--source
  '(seq
    ;; Closure objects (heap kind 23): the first slot holds the
    ;; (closure ENV ARGS . BODY) cons WORD.
    (defun nl_cl_unwrap (w)
      (if (vw-is vectorlike w)
          (if (< w 4096) w
            (if (= (logand (ptr-read-u8 (vw-addr vectorlike w) 0) 63) 23) (ptr-read-u64 (vw-addr vectorlike w) 8) w))
        (if (vw-is view w)
            (if (< w 4096) w
              (if (= (ptr-read-u8 w 0) 23) (ptr-read-u64 (ptr-read-u64 w 8) 8) w))
          w)))
    (defun nl_cl_wrap (c)
      (let* ((obj (nl_alloc_vector 4)))
        (seq (ptr-write-u64 obj 0 (+ 1024 23))
             (ptr-write-u64 obj 8 c)
             ;; The prepared FX record, its entry kind, and its epoch.
             (ptr-write-u64 obj 16 (vw-nil))
             (ptr-write-u64 obj 24 (vw-nil))
             (ptr-write-u64 obj 32 (vw-nil))
             (vw-ref vectorlike obj))))
    ;; A Lisp primitive reports as a subr. It has the ordinary closure's
    ;; prepared-entry slots followed by its name.
    (defun nl_cl_prim_wrap (c name)
      (let* ((obj (nl_alloc_vector 5)))
        (seq (ptr-write-u64 obj 0 (+ 1280 23))
             (ptr-write-u64 obj 8 c)
             (ptr-write-u64 obj 16 (vw-nil))
             (ptr-write-u64 obj 24 (vw-nil))
             (ptr-write-u64 obj 32 (vw-nil))
             (ptr-write-u64 obj 40 name)
             (vw-ref vectorlike obj))))
    ;; The name WORD of a Lisp primitive (a WORD or a view), else 0.
    (defun nl_k23_name (w)
      (let* ((box (if (vw-is vectorlike w)
                      (if (< w 4096) 0 (vw-addr vectorlike w))
                    (if (vw-is view w)
                        (if (< w 4096) 0
                          (if (= (ptr-read-u8 w 0) 23) (ptr-read-u64 w 8) 0))
                      0))))
        (if (= box 0) 0
          (if (= (logand (ptr-read-u8 box 0) 63) 23)
              (let* ((size (sar (ptr-read-u64 box 0) 8)))
                ;; A primitive's name is the last slot in either layout.
                (if (or (= size 2) (= size 5)) (ptr-read-u64 box (* size 8)) 0))
            0))))
    (defun nl_sf_lambda_fill (buf s1)
      (and (ptr-write-u8 buf 0 99)
           (ptr-write-u8 buf 1 108)
           (ptr-write-u8 buf 2 111)
           (ptr-write-u8 buf 3 115)
           (ptr-write-u8 buf 4 117)
           (ptr-write-u8 buf 5 114)
           (ptr-write-u8 buf 6 101)
           (sexp-write-symbol s1 buf 7)
           (dealloc-bytes buf 7 1)))

    (defun nl_sf_lambda_alloc_sym (s1 _pad)
      (nl_sf_lambda_fill (alloc-bytes 7 1) s1))

    (defun nl_sf_lambda_with_sym_w (sym-ok tail sym roots)
      (if sym-ok (nelisp_cons_construct_w sym tail 0) (nl_abi_fail 1 0)))

    (defun nl_sf_lambda_with_tail_w (tail roots)
      (let* ((sym (alloc-bytes (vw-slot) 8)))
        (ptr-write-u64 roots 8 tail)
        (ptr-write-u64 roots 16 sym)
        (nl_sf_lambda_with_sym_w (nl_sf_lambda_alloc_sym sym 0) tail sym roots)))

    (defun nl_sf_lambda_captured_w (captured args roots)
      (if (= captured 0) (vw-exit)
        (seq
         (ptr-write-u64 roots 8 captured)
         ;; A nonempty lexical marker distinguishes (closure (t) ...).
         (let* ((capture (if (= captured (vw-nil)) (nelisp_cons_construct_w (vw-t) (vw-nil) 0) captured)))
           (ptr-write-u64 roots 8 capture)
           (nl_sf_lambda_with_tail_w (nelisp_cons_construct_w capture args 0) roots)))))

    ;; Literal annotations already have the closure's metadata shape.
    (defun nl_sf_lambda_literal_doc_p (expr)
      (let* ((tag (nl_val_tag expr)))
        (if (= tag 7)
            (let* ((head (nl_cons_car_word expr))
                   (tail (nl_cons_cdr_word expr)))
              (and (= (nl_val_tag head) 4) (= (sexp-name-eq head "quote") 1)
                   (= (nl_val_tag tail) 7) (= (nl_cons_cdr_word tail) (vw-nil))))
          (and (/= tag 4) (/= tag 16)))))

    (defun nl_sf_lambda_doc_slot_w (marker value)
      (let* ((tag (nl_val_tag value)))
        (if (or (= tag 5) (= tag 6) (= tag 14) (= tag 15)) value
          (let* ((quote-view (alloc-bytes (vw-slot) 8)))
            (seq
             (sexp-write-symbol-lit quote-view "quote")
             (nelisp_cons_construct_w marker
                                      (nelisp_cons_construct_w
                                       (nelisp_cons_construct_w quote-view
                                                                (nelisp_cons_construct_w value (vw-nil) 0) 0)
                                       (vw-nil) 0) 0))))))

    ;; GNU eval.c `Ffunction': evaluate computed documentation in the
    ;; defining environment and store its value where a docstring (or the
    ;; OClosure type) is kept.
    (defun nl_sf_lambda_documented_args_w (args env roots)
      (let* ((body (nl_cons_cdr_word args))
             (form (nl_cons_car_word body)))
        (if (and (/= form 0) (= (nl_val_tag form) 7)
                 (let* ((name (nl_cons_car_word form)))
                   (and (= (nl_val_tag name) 4) (= (sexp-name-eq name ":documentation") 1))))
            (let* ((operands (nl_cons_cdr_word form))
                   (expr (if (= operands (vw-nil)) (vw-nil) (nl_cons_car_word operands))))
              (cond
               ((= expr 0) (nl_abi_fail (bf_wrong_type_listp operands) 0))
               ((and (= (nl_val_tag operands) 7) (= (nl_cons_cdr_word operands) (vw-nil))
                     (= (nl_sf_lambda_literal_doc_p expr) 1)) args)
               (t
                (let* ((marker (nl_cons_car_word form))
                       (value (extern-call nelisp_eval_call_w expr env 0)))
                  (if (= value (vw-exit)) (vw-exit)
                    (let* ((args (ptr-read-u64 roots 0))
                           (rest (nl_cons_cdr_word (nl_cons_cdr_word args)))
                           (doc (nl_sf_lambda_doc_slot_w marker value))
                           (tail (if (= rest (vw-nil)) (nelisp_cons_construct_w (vw-nil) (vw-nil) 0) rest))
                           ;; A nil value with no interactive form leaves no
                           ;; docstring slot, as `make-interpreted-closure' does.
                           (normalized (nelisp_cons_construct_w (nl_cons_car_word args)
                                                                (if (and (= value (vw-nil)) (= (nl_closure_iform_p rest) 0))
                                                                    tail
                                                                  (nelisp_cons_construct_w doc tail 0))
                                                                0)))
                      (seq (ptr-write-u64 roots 0 normalized) normalized)))))))
          args)))

    (defun nl_sf_lambda_w (args env _pad s1)
      (if (= (nl_val_tag args) 7)
          ;; Doc 216 S6.2: three precise WORD roots (args, capture/tail,
          ;; the closure symbol) in one root-stack frame.
          (let* ((mark (nl_root_mark env)) (roots (nl_root_frame env 3)))
            (if (= roots 0) (nl_abi_fail 1 0)
              (seq
               (ptr-write-u64 roots 0 args)
               (let* ((args (nl_sf_lambda_documented_args_w args env roots))
                      (word (if (= args (vw-exit)) (vw-exit)
                              (nl_sf_lambda_captured_w
                               (nl_env_capture_lexical_filtered_w env args 0 0) args roots))))
                 (nl_root_release env mark)
                 ;; The closure is a heap-kind-23 object around the cons.
                 (if (= word (vw-exit)) (vw-exit) (nl_cl_wrap word))))))
        (nl_abi_fail 1 0)))

    (defun nl_sf_lambda (args env out s1)
      (nl_abi_word_to_rc (nl_sf_lambda_w args env 0 s1) out)))
  "WORD-valued lambda construction, with a single legacy publication boundary.")

(provide 'nelisp-cc-sf-lambda)
;;; nelisp-cc-sf-lambda.el ends here
