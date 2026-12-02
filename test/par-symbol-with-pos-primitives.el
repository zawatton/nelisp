;;; par-symbol-with-pos-primitives.el --- GNU 31.1 positioned-symbol primitive parity -*- lexical-binding: t; -*-

(require 'bytecomp)

(defvar par-swpp--variable 41)
(defmacro par-swpp--macro (x) x)
(defun par-swpp--function (x) x)
(defconst par-swpp--bytecode-symbol-value
  (byte-compile '(lambda (sym) (symbol-value sym))))
(defconst par-swpp--bytecode-set
  (byte-compile '(lambda (sym value) (set sym value))))
(put 'par-swpp--function 'par-swpp-property 81)
(autoload 'par-swpp--autoload "par-swpp-unused" nil t)

(defun par-swpp--capture (thunk)
  (condition-case err
      (list 'ok (funcall thunk))
    (error (list 'error (car err)))))

(defun par-swpp--function-shape (definition)
  (and (consp definition) (eq (car definition) 'macro)))

(dolist (enabled '(nil t))
  (let* ((symbols-with-pos-enabled enabled)
         (macro (position-symbol 'par-swpp--macro 33))
         (fn-symbol (position-symbol 'par-swpp--function 34))
         (variable (position-symbol 'par-swpp--variable 35))
         (keyword (position-symbol :par-swpp-keyword 36))
         (interned (position-symbol 'par-swpp--function 37))
         (autoload (position-symbol 'par-swpp--autoload 38))
         (fset-name (position-symbol 'par-swpp--fset-name 39))
         (defalias-name (position-symbol 'par-swpp--defalias-name 40)))
    (prin1
     (list enabled
           (cons 'symbolp (par-swpp--capture (lambda () (symbolp macro))))
           (cons 'fboundp (par-swpp--capture (lambda () (fboundp macro))))
           (cons 'boundp (par-swpp--capture (lambda () (boundp variable))))
           (cons 'symbol-name (par-swpp--capture (lambda () (symbol-name macro))))
           (cons 'eq (par-swpp--capture (lambda () (eq macro 'par-swpp--macro))))
           (cons 'memq
                 (par-swpp--capture
                  (lambda () (and (memq macro '(other par-swpp--macro)) t))))
           (cons 'assq
                 (par-swpp--capture
                  (lambda () (and (assq macro '((other . 1) (par-swpp--macro . 1))) t))))
           (cons 'symbol-function
                 (par-swpp--capture
                  (lambda () (par-swpp--function-shape (symbol-function macro)))))
           (cons 'indirect-function
                 (par-swpp--capture
                  (lambda () (par-swpp--function-shape (indirect-function macro)))))
           (cons 'macrop (par-swpp--capture (lambda () (macrop macro))))
           (cons 'functionp (par-swpp--capture (lambda () (functionp macro))))
           (cons 'special-form-p (par-swpp--capture (lambda () (special-form-p macro))))
           (cons 'functionp-positioned-function
                 (par-swpp--capture (lambda () (functionp fn-symbol))))
           (cons 'funcall-positioned-function
                 (par-swpp--capture
                  (lambda () (funcall fn-symbol 'positioned-call-ok))))
           (cons 'apply-positioned-function
                 (par-swpp--capture
                  (lambda () (apply fn-symbol '(positioned-apply-ok)))))
           (cons 'funcall-positioned-builtin
                 (par-swpp--capture
                  (lambda ()
                    (funcall (position-symbol 'memq 44)
                             'par-swpp--function
                             '(other par-swpp--function)))))
           (cons 'special-form-p-positioned-if
                 (par-swpp--capture
                  (lambda () (special-form-p (position-symbol 'if 43)))))
           (cons 'fset
                 (par-swpp--capture
                  (lambda ()
                    (fset fset-name '(lambda () par-swpp-fset-ok))
                    (fboundp 'par-swpp--fset-name))))
           (cons 'defalias
                 (par-swpp--capture
                  (lambda ()
                    (defalias defalias-name 'par-swpp--function)
                    (fboundp 'par-swpp--defalias-name))))
           (cons 'put/get
                 (par-swpp--capture
                  (lambda ()
                    (put fn-symbol 'par-swpp-new-property 82)
                    (get fn-symbol 'par-swpp-new-property))))
           (cons 'symbol-value
                 (par-swpp--capture (lambda () (symbol-value variable))))
           (cons 'bytecode-symbol-value
                 (par-swpp--capture
                  (lambda () (funcall par-swpp--bytecode-symbol-value variable))))
           (cons 'set/symbol-value
                 (par-swpp--capture
                  (lambda ()
                    (set variable 42)
                    (symbol-value variable))))
           (cons 'default-value
                 (par-swpp--capture (lambda () (default-value variable))))
           (cons 'bytecode-set
                 (par-swpp--capture
                  (lambda () (funcall par-swpp--bytecode-set variable 43))))
           (cons 'bytecode-symbol-value-void
                 (par-swpp--capture
                  (lambda ()
                    (funcall par-swpp--bytecode-symbol-value
                             (position-symbol 'par-swpp--bytecode-void 47)))))
           (cons 'bytecode-set-nil
                 (par-swpp--capture
                  (lambda ()
                    (funcall par-swpp--bytecode-set
                             (position-symbol 'nil 48) nil))))
           (cons 'bytecode-set-keyword-self
                 (par-swpp--capture
                  (lambda ()
                    (funcall par-swpp--bytecode-set keyword keyword))))
           (cons 'bytecode-set-keyword-other
                 (par-swpp--capture
                  (lambda ()
                    (funcall par-swpp--bytecode-set keyword :other))))
           (cons 'special-variable-p
                 (par-swpp--capture (lambda () (special-variable-p variable))))
           (cons 'keywordp
                 (par-swpp--capture (lambda () (keywordp keyword))))
           (cons 'get
                 (par-swpp--capture (lambda () (get fn-symbol 'par-swpp-property))))
           (cons 'autoloadp
                 (par-swpp--capture
                  (lambda () (autoloadp (symbol-function autoload)))))
           (cons 'autoloadp-positioned-symbol
                 (par-swpp--capture (lambda () (autoloadp autoload))))
           (cons 'func-arity
                 (par-swpp--capture (lambda () (func-arity fn-symbol))))
           (cons 'intern-soft
                 (par-swpp--capture
                  (lambda ()
                    (let ((found (intern-soft interned)))
                      (list (eq found interned)
                            (symbol-with-pos-p found)
                            (and (symbol-with-pos-p found)
                                 (= (symbol-with-pos-pos found) 37)))))))
           (cons 'function-get
                 (par-swpp--capture
                  (lambda () (function-get fn-symbol 'par-swpp-property)))))
     )
    (terpri)))

;;; par-symbol-with-pos-primitives.el ends here
