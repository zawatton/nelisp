;;; nelisp-special-form-head-test.el --- compiler reader-head precedence -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'nelisp-bytecode)
(require 'nelisp-artifact)
(require 'nelisp-aot-compiler)
(require 'nelisp-prelude-bytecode)
(defvar nelisp--fx-called nil)
(defvar nelisp--fx-missing nil)

;; Load only the VM compiler and its data, without running the prelude on Emacs.
(let ((names '(nelisp--fx-inline-ops nelisp--fx-declared nelisp--fx-special-p
               nelisp--fx-special-gen nelisp--fx-alias-hints nelisp--fx-expand nelisp--fx-native-heads
               nelisp--fx-native-macro-environment nelisp--fx-outer-env
               nelisp--fx-mentions-p nelisp--fx-rebinds-p nelisp--fx-setq-targets
               nelisp--fx-compile nelisp--fx-cap-names nelisp--fx-cap-names nelisp--fxc-out nelisp--fxc-pc nelisp--fxc-nloc nelisp--fxc-patches
               nelisp--fxc-labels nelisp--fxc-nlab nelisp--fxc-depth nelisp--fxc-maxdepth
               nelisp--fxc-lexlets nelisp--fxc-alias-hints nelisp--fxc-mutated
               nelisp--fxc-nparams nelisp--fxc-ir nelisp--fxc-vars
               nelisp--fxc-emit nelisp--fxc-irk nelisp--fxc-label nelisp--fxc-place
               nelisp--fxc-jump nelisp--fxc-unsupported nelisp--fxc-body nelisp--fxc-comp
               nelisp--fx-want-ir nelisp--fx-cap-arity nelisp--fx-cap-max nelisp--fx-arglist-shape
               nelisp--fx-simple-arg-p nelisp--fx-hopeless-heads nelisp--fx-hopeless-p
               nelisp--fx-loopy-p nelisp--fx-ir-table nelisp--fx-macros-used
               ;; 14bfa2a7f: the compiler reads this switch (a defvar, not a defun).
               nelisp-fx-inline-local-lambdas
               nelisp-fx-inline-inner-binders
               nelisp--fx-ll--acc
               nelisp--fx-ll--same
               nelisp--fx-ll--occ
               nelisp--fx-ll--syms-1
               nelisp--fx-ll--syms
               nelisp--fx-ll--okvar
               nelisp--fx-ll--call-p
               nelisp--fx-ll--calls
               nelisp--fx-ll--rw-list
               nelisp--fx-ll--rewrite
               nelisp--fx-ll--user-binder-p
               nelisp--fx-ll--bound-add
               nelisp--fx-ll--bound-go
               nelisp--fx-ll--bound
               nelisp--fx-ll--lambda-of
               nelisp--fx-ll--declared
               nelisp--fx-ll--free-fail
               nelisp--fx-ll--free-forms
               nelisp--fx-ll--free-names
               nelisp--fx-ll--free-params
               nelisp--fx-ll--free-lambda
               nelisp--fx-ll--free-code
               nelisp--fx-ll--free
               nelisp--fx-ll--params-ok-p
               nelisp--fx-ll--any-memq
               nelisp--fx-ll--admit-p
               nelisp--fx-ll--node
               nelisp--fx-ll--walk-list
               nelisp--fx-ll--walk
               ;; c6 split the compiler driver out of `nelisp--fx-compile'.
               nelisp--fx-compile-1 nelisp--fx-dynamic nelisp--fx-boxed-names nelisp--fxc-boxed
               nelisp--fx-inline-local-lambdas)))
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name "../scripts/nelisp-stdlib-prelude.el"
                       (file-name-directory (or load-file-name buffer-file-name))))
    (goto-char (point-min))
    (condition-case nil
        (while t
          (let ((form (read (current-buffer))))
            (cond
             ((memq (cadr form) names)
              (eval form t)
              (setq names (cl-remove (cadr form) names :count 1)))
             ;; The rest of the compiler and its dynamic state, wherever declared.
             ((and (memq (car-safe form) '(defun defvar defconst))
                   (string-prefix-p "nelisp--fx" (symbol-name (cadr form)))
                   (not (fboundp (cadr form))))
              (eval form t)))))
      (end-of-file nil))))
;; Expand the compiler's own cl-labels before mocking source macro expansion.
(byte-compile 'nelisp--fx-compile)

(ert-deftest special-head/fx-declines-unlowered-syntax ()
  (dolist (form '((lambda () 42) (defalias 'x 'car)))
    (should-not (nelisp--fx-compile form))))

(ert-deftest special-head/fx-lowers-throw ()
  ;; `throw' stopped being declined when f7f36a453 lowered every valid
  ;; GNU 31.1 opcode (the result carries the throw opcode, 27).
  (should (nelisp--fx-compile '(throw 'tag 42))))

(ert-deftest special-head/fx-shields-native-macros ()
  (dolist (form '((when t 42) (unless nil 42) (prog2 1 42 3)
                  (dolist (x '(1 2)) (+ x 1))))
    (let* ((head (car form))
           (expected (nelisp--fx-compile form)))
      (should expected)
      (let ((original (symbol-function 'macroexpand-all)))
        (cl-letf (((symbol-function 'macroexpand-all)
                   (lambda (source &optional env)
                     (funcall original source
                              (append env (list (cons head (lambda (&rest _) '(quote wrong)))))))))
          (let ((actual (nelisp--fx-compile form)))
            (should actual)
            ;; Entry guards retain fresh dolist gensyms; compare the code.
            (aset (car expected) 1 nil)
            (aset (car actual) 1 nil)
            (should (equal expected actual))))))))

(ert-deftest special-head/private-bytecode-declines-native-calls ()
  (dolist (form '((defalias 'x 'car) (dolist (x '(1)) x)))
    (should-error (nelisp-bc-compile form) :type 'nelisp-bc-unimplemented)))

(ert-deftest special-head/artifact-shields-native-macros ()
  (let ((form '(when t 42)))
    (should (equal form (nelisp-artifact--macroexpand-body form)))))

(ert-deftest special-head/private-bytecode-host-shields-native-macros ()
  (let ((saved nelisp--fx-native-macro-environment))
    (unwind-protect
        (progn
          (makunbound 'nelisp--fx-native-macro-environment)
          (cl-letf (((symbol-function 'when) '(macro lambda (&rest _) '(quote wrong))))
            (should (equal '(when t 42) (nelisp-bc-macroexpand-source '(when t 42))))))
      (setq nelisp--fx-native-macro-environment saved))))

(ert-deftest special-head/short-prog2-has-no-effects ()
  ;; The short form is still declined (as `nil' once was, before the
  ;; compiler began lowering a bare `nil'), so the error form never runs.
  (should-not (nelisp--fx-compile '(prog2 (error "not evaluated"))))
  (should (equal 0 (nelisp-aot-compiler--preprocess-source '(prog2 (error "not evaluated")))))
  (should-not (nelisp-bc-run (nelisp-bc-compile '(prog2 (error "not evaluated"))))))

(ert-deftest special-head/gnu-adoption-retains-source ()
  (dolist (body '((throw 'tag 42) (defalias 'x 'car)))
    (let* ((source (format "(defun source-head () %S)\n" body))
           (result (nelisp-prelude-bytecode-transform source "head.el" nil t)))
      (should (= 0 (nth 1 result)))
      (should (equal source (car result)))
      (should (equal "native-special-head-requires-source" (nth 4 (car (nth 2 result)))))))
  (should-not (nelisp-prelude-bytecode--unlowered-native-head-p '(funcall #'throw 'tag 42)))
  (should-not (nelisp-prelude-bytecode--unlowered-native-head-p '(quote (throw tag 42)))))

(ert-deftest special-head/gnu-adoption-retains-macro-generated-throw ()
  (let* ((source "(defmacro vsh-escape () (list 'throw (list 'quote 'tag) 42))\n(defun vsh-generated () (vsh-escape))\n")
         (result (nelisp-prelude-bytecode-transform source "generated.el" nil t)))
    (should (= 0 (nth 1 result)))
    (should (equal "native-special-head-requires-source" (nth 4 (car (nth 2 result)))))))

(ert-deftest special-head/gnu-whole-file-retains-replaced-native-macros ()
  (dolist (form '((when t 42) (unless nil 42) (prog2 1 42 3)
                  (dolist (x '(1 2)) 42)))
    (let* ((source (format "(defmacro %S (&rest ignored) '(quote wrong))\n(defun vsh-vendor () %S)\n"
                           (car form) form))
           (result (nelisp-prelude-bytecode-vendor-transform source "head.el" nil 15)))
      (should (= 0 (nth 1 result)))
      (should (string-match-p "defun vsh-vendor" (car result)))
      (should (equal "native-special-head-macro-requires-source" (nth 4 (car (last (nth 2 result)))))))))

(ert-deftest special-head/aot-throw-is-not-tail-self-call ()
  (let ((found (list nil)))
    (should (equal '(throw tag value)
                   (nelisp-aot-compiler--tco-walk
                    '(throw tag value) 'throw '(tag value) 2 'continue '(a b) found)))
    (should-not (car found))))

(ert-deftest special-head/aot-same-unit-throw-uses-exit-bridge ()
  (let ((ir (nelisp-aot-compiler--parse
             '(seq
               (defun throw ((out :type sexp) (mirror :type sexp)
                             (frames :type sexp) (scratch :type sexp)
                             (name_slot :type sexp) (value :type sexp))
                 (throw 'done value)))))
        (calls nil))
    (nelisp-aot-compiler--walk-ir
     ir (lambda (node)
          (when (eq (nelisp-aot-compiler--ir-kind node) 'extern-call)
            (push (nelisp-aot-compiler--ir-get node :name) calls))))
    (should (memq 'nelisp_aot_throw calls))))

(ert-deftest special-head/aot-does-not-expand-native-heads ()
  (let ((original (symbol-function 'macroexpand)))
    (cl-letf (((symbol-function 'macroexpand)
               (lambda (form &optional env)
                 (if (memq (car-safe form) '(when unless prog2 dolist throw))
                     '(quote wrong)
                   (funcall original form env)))))
      (dolist (form '((when t 42) (unless nil 42) (prog2 1 42 3)
                     (dolist (x '(1 2)) x) (throw 'tag 42)))
        (should-not (equal '(quote wrong)
                           (nelisp-aot-compiler--preprocess-source form)))))))

(ert-deftest special-head/aot-declines-nested-defalias ()
  (should-error (nelisp-aot-compiler--parse
                 '(defun caller () (defalias 'x 'car)))
                :type 'nelisp-aot-compiler-error))

(provide 'nelisp-special-form-head-test)
;;; nelisp-special-form-head-test.el ends here
