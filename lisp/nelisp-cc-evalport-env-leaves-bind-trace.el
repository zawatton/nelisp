;;; nelisp-cc-evalport-env-leaves-bind-trace.el --- opt-in binder tracing -*- lexical-binding: t; -*-
;;; Code:
(require 'cl-lib)
(defvar nelisp-cc-evalport-env-leaves-bind--source)
(defconst nelisp-cc-evalport-env-leaves-bind--trace-source '(seq (defun nl_bf_arity_trace_write_marker (sym_slot) (let* ((buf (alloc-bytes 40 1))) (seq (ptr-write-u64 buf 0 7074434230661178734) (ptr-write-u64 (+ buf 8) 0 3271131133926274169) (ptr-write-u64 (+ buf 16) 0 7955998162902346090) (ptr-write-u64 (+ buf 24) 0 3271129974537727332) (ptr-write-u64 (+ buf 32) 0 28259013852491365) (nl_alloc_symbol buf 39 sym_slot)))) (defun nl_bf_arity_trace_write_name (sym_slot) (let* ((buf (alloc-bytes 40 1))) (seq (ptr-write-u64 buf 0 3255381746650998126) (ptr-write-u64 (+ buf 8) 0 8388352524414050668) (ptr-write-u64 (+ buf 16) 0 8241918702437098029) (ptr-write-u64 (+ buf 24) 0 7161130725800506473) (ptr-write-u64 (+ buf 32) 0 101) (nl_alloc_symbol buf 33 sym_slot)))) (defun nl_bf_arity_trace_write_int (value slot) (seq (ptr-write-u64 slot 0 2) (ptr-write-u64 (+ slot 8) 0 value) (ptr-write-u64 (+ slot 16) 0 0) (ptr-write-u64 (+ slot 24) 0 0))) (defun nl_bf_arity_trace (env required got) (let* ((marker (alloc-bytes (vw-slot) 8)) (bound 0) (name (alloc-bytes (vw-slot) 8)) (required-slot (alloc-bytes (vw-slot) 8)) (got-slot (alloc-bytes (vw-slot) 8)) (nil-slot (alloc-bytes (vw-slot) 8)) (tail (alloc-bytes (vw-slot) 8)) (trace (alloc-bytes (vw-slot) 8)) (mirror (+ env 0)) (frames (+ env 32))) (seq (nl_bf_arity_trace_write_marker marker) (if (> (setq bound (nelisp_env_lookup_value_w mirror frames marker 0)) 2) (if (= (nl_word_tag64 bound) 0) 0 (seq (nl_bf_arity_trace_write_name name) (nl_bf_arity_trace_write_int required required-slot) (nl_bf_arity_trace_write_int got got-slot) (nl_env_write_nil_slot nil-slot) (seq (nelisp_cons_construct got-slot nil-slot tail) (nelisp_cons_construct required-slot tail trace)) (nl_env_set_value env name trace))) 0)))) (defun nl_bf_err_arity (env required got) (seq (nl_bf_arity_trace env required got) (let* ((tag_slot (alloc-bytes (vw-slot) 8)) (lambda_slot (alloc-bytes (vw-slot) 8)) (inner_cdr (alloc-bytes (vw-slot) 8)) (lambda_pair (alloc-bytes (vw-slot) 8)) (signal_slot (alloc-bytes (vw-slot) 8))) (seq (nl_bf_err_arity_write_wna_sym tag_slot) (nl_bf_err_arity_write_lambda_sym lambda_slot) (seq (nelisp_cons_construct (vw-fixnum got) (vw-nil) inner_cdr) (nelisp_cons_construct lambda_slot inner_cdr lambda_pair) (nelisp_cons_construct tag_slot lambda_pair signal_slot)) (nl_env_stash_signal env signal_slot)))))))
(let ((source nelisp-cc-evalport-env-leaves-bind--source))
  (setq nelisp-cc-evalport-env-leaves-bind--source
        (cons 'seq
              (append (cl-remove-if
                       (lambda (form)
                         (and (eq (car-safe form) 'defun)
                              (eq (cadr form) 'nl_bf_err_arity)))
                       (cdr source))
                      (cdr nelisp-cc-evalport-env-leaves-bind--trace-source)))))
(provide 'nelisp-cc-evalport-env-leaves-bind-trace)
;;; nelisp-cc-evalport-env-leaves-bind-trace.el ends here
