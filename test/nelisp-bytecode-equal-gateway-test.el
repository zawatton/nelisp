;;; nelisp-bytecode-equal-gateway-test.el --- Opcode154 route -*- lexical-binding: t; -*-
(require 'ert)
(require 'cl-lib)
(require 'nelisp-standalone-build)

(defun bce-test-find (tree predicate)
  "Return the first subtree satisfying PREDICATE."
  (cond ((funcall predicate tree) tree)
        ((consp tree) (or (bce-test-find (car tree) predicate)
                         (bce-test-find (cdr tree) predicate)))))

(defun bce-test-function (name)
  (cl-find-if (lambda (form) (and (eq (car-safe form) 'defun)
                                (eq (cadr form) name)))
              (append nelisp-standalone--applyfn-fast-list-helpers
                      nelisp-standalone--applyfn-bytecode-helpers)))

(defconst bce-test-expected-arm
  '((= base 154)
    (if (= (wf_bytecode_call_named_scratch env mem sp 2
                                          (wf_bytecode_name_equal_addr) 5 curfp) 0)
        (setq sp (- sp 1))
      (setq done 4))))

(defun bce-test-arm-valid (arm)
  "Fail closed on routing, arity, provider mode or success/error mutations."
  (unless (equal arm bce-test-expected-arm) (error "Invalid opcode154 route"))
  t)

(ert-deftest bce-production-opcode-and-static-name ()
  (should (equal (cl-remove-if-not (lambda (f) (eq (car-safe f) 'data-blob))
                                  nelisp-standalone--applyfn-bytecode-helpers)
                 '((data-blob wf_bytecode_name_equal_bytes "equal" rodata)
                   (data-blob wf_bytecode_builtin_name_bytes "builtin" rodata))))
  (should (bce-test-arm-valid
           (bce-test-find (bce-test-function 'wf_bytecode_execute_frame)
                          (lambda (x) (equal (car-safe x) '(= base 154)))))))

(ert-deftest bce-old-leaf-route-is-rejected ()
  (should-error
   (bce-test-arm-valid
    '((= base 154)
      (seq (ptr-write-u64 next 0
             (if (= (bf_equal2
                     (wf_bytecode_w_view (heap-read-u64 next 0) (wf_bytecode_scratch curfp))
                     (wf_bytecode_w_view (heap-read-u64 top 0) (+ (wf_bytecode_scratch curfp) 32))) 1) 7 3))
           (setq sp (- sp 1)))))))

(ert-deftest bce-error-pop-and-result-order-mutations-are-rejected ()
  (dolist (arm
           '(((= base 154) (seq (setq sp (- sp 1))
                                (wf_bytecode_call_named env mem sp 2
                                  (data-addr wf_bytecode_name_equal_bytes) 5)))
             ((= base 154) (if (= (wf_bytecode_call_named env mem sp 2
                                   (wf_bytecode_name_equal_addr) 5) 0)
                               (setq sp (- sp 1)) (setq sp (- sp 1))))
             ((= base 154) (if (= (wf_bytecode_call_named_value env mem sp 2
                                   (data-addr wf_bytecode_name_equal_bytes) 5 1) 0)
                               (setq sp (- sp 1)) (setq done 4)))))
    (should-error (bce-test-arm-valid arm))))

(ert-deftest bce-existing-gateway-mode-result-store-and-roots ()
  (should (equal (cdddr (bce-test-function 'wf_bytecode_call_named))
                 '((wf_bytecode_call_named_value env mem sp argc name name_len 0))))
  (let ((gateway (bce-test-function 'wf_bytecode_call_named_value_scratch)))
    (should (bce-test-find gateway
              (lambda (x) (equal x '(heap-read-u64 (+ mem (* (+ first (- k 1)) 8)) 0)))))
    (should (bce-test-find gateway
              (lambda (x) (equal x '(setq rw (nl_apply_function_w func arglist env 0))))))
    (should (bce-test-find gateway
              (lambda (x) (equal x '(nl_alloc_symbol_cached name name_len sym)))))
    (should (bce-test-find gateway
              (lambda (x) (equal x '(wf_bytecode_scratch curfp)))))
    (should (bce-test-find gateway
              (lambda (x) (equal x '(wf_bytecode_stable_symbol_w env sym-view)))))
    (let ((stable (bce-test-function 'wf_bytecode_stable_symbol_w)))
      (should stable)
      (should (bce-test-find stable (lambda (x) (equal x '(nl_word_canon view)))))
      (should (bce-test-find stable (lambda (x) (equal x '(nl_symobj_of view)))))
      (should (bce-test-find stable (lambda (x) (equal x '(alloc-bytes 32 8)))))
      (should (bce-test-find stable (lambda (x) (equal x '(nl_sexp_clone_into view clone)))))
      (should (bce-test-find stable
                (lambda (x) (equal x '(nl_abi_fail (bf_signal_memory_full) 0))))))
    (should (bce-test-find gateway
              (lambda (x) (equal x '(data-addr wf_bytecode_builtin_name_bytes)))))
    (should (bce-test-find gateway
              (lambda (x) (equal x '(if (/= rw 0)
                                        (seq (ptr-write-u64 (+ mem (* first 8)) 0 rw) 0)
                                      1))))))
  (should (bce-test-find (bce-test-function 'wf_bytecode_execute_frame)
            (lambda (x) (and (consp x) (eq (car x) 'nl_root_frame)))))
  (should-not (bce-test-find (bce-test-function 'wf_bytecode_call_named_value_scratch)
                             (lambda (x) (equal x '(alloc-bytes 32 8)))))
  (should-not (bce-test-find (bce-test-function 'wf_bytecode_call_named_value_scratch)
                             (lambda (x) (equal x '(alloc-bytes 8 8)))))
  (should (bce-test-find (bce-test-function 'wf_bytecode_execute_frame)
            (lambda (x) (equal x '(wf_bytecode_call_named_scratch
                                   env mem sp 2
                                   (wf_bytecode_name_equal_addr) 5 curfp))))))

(ert-deftest bce-named-gateways-keep-public-arities-and-alias-slow-view ()
  (should (equal (nth 2 (bce-test-function 'wf_bytecode_call_primitive))
                 '(env mem sp opcode)))
  (should (equal (nth 2 (bce-test-function 'wf_bytecode_call_primitive_slow))
                 '(env mem sp opcode)))
  (dolist (name '(wf_bytecode_call_named_value
                  wf_bytecode_call_arith_named
                  wf_bytecode_call_primitive_slow))
    (let ((legacy (bce-test-function name)))
      (should legacy)
      (should-not (bce-test-find legacy
                    (lambda (x) (and (symbolp x) (eq x 'curfp)))))
      (should-not (bce-test-find legacy
                    (lambda (x) (and (symbolp x)
                                    (memq x '(scratch sym-view builtin-view))))))
      (should-not (bce-test-find legacy
                    (lambda (x) (memq (car-safe x)
                                      '(nl_word_canon nl_symobj_of nl_sexp_clone_into
                                        wf_bytecode_stable_symbol_w)))))
      (should-not (bce-test-find legacy
                    (lambda (x) (memq (car-safe x)
                                      '(wf_bytecode_call_named_value_scratch
                                        wf_bytecode_call_arith_named_scratch
                                        wf_bytecode_call_primitive_slow_scratch)))))))
  (let ((slow (bce-test-function 'wf_slow_named_w)))
    (should (bce-test-find slow
              (lambda (x) (equal x '(nl_alloc_symbol buf len buf)))))
    (should (bce-test-find slow
              (lambda (x) (equal x '(alloc-bytes 32 8)))))
    (should-not (bce-test-find slow
                  (lambda (x) (equal x '(alloc-bytes 32 1)))))
    (should-not (bce-test-find slow
                  (lambda (x) (equal x '(alloc-bytes 32 1)))))))

(ert-deftest bce-fast-run-uses-legacy-buffer-gateways ()
  (dolist (name '(wf_bytecode_buffer_u4a_legacy
                  wf_bytecode_buffer_u4c_legacy))
    (let ((legacy (bce-test-function name)))
      (should legacy)
      (should-not (bce-test-find legacy
                    (lambda (x) (and (symbolp x) (eq x 'curfp)))))
      (should-not (bce-test-find legacy
                    (lambda (x) (eq (car-safe x)
                                   'wf_bytecode_call_named_value_scratch))))))
  (let ((fast (bce-test-function 'wf_bytecode_w_fast_run)))
    (should (bce-test-find fast
              (lambda (x) (eq (car-safe x) 'wf_bytecode_buffer_u4a_legacy))))
    (should (bce-test-find fast
              (lambda (x) (eq (car-safe x) 'wf_bytecode_buffer_u4c_legacy)))))
  (let ((frame (bce-test-function 'wf_bytecode_execute_frame)))
    (should (bce-test-find frame
              (lambda (x) (and (eq (car-safe x) 'wf_bytecode_buffer_u4a)
                               (eq (car (last x)) 'curfp)))))
    (should (bce-test-find frame
              (lambda (x) (and (eq (car-safe x) 'wf_bytecode_buffer_u4c)
                               (eq (car (last x)) 'curfp)))))))

(ert-deftest bce-boxed-provider-and-bootstrap-contracts-unchanged ()
  (let ((boxed (bce-test-function 'wf_bytecode_w_boxed))
        (bridge (cl-find-if (lambda (f) (eq (cadr f) 'bf_n2_call_lisp_equal_w))
                            (nelisp-standalone--n2-lisp-delegates))))
    (should boxed)
    (should-not (bce-test-find boxed
                  (lambda (x) (memq (car-safe x)
                                    '(wf_bytecode_call_named wf_bytecode_call_named_value
                                      nl_apply_function_w bf_n2_call_lisp_equal_w)))))
    (should (bce-test-find bridge (lambda (x) (equal x '(bf_equal_w args 0)))))
    (should (bce-test-find bridge
              (lambda (x) (equal x '(nl_apply_function_w function-word args env 0)))))))

(provide 'nelisp-bytecode-equal-gateway-test)
