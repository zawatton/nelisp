;;; -*- lexical-binding: t; -*-
;; Dynamic binding, unwind-protect, catch and signals across calls:
;; compared between GNU, NeLisp and the wasm module.

(defmacro nlw-test (form)
  `(progn (prin1 (condition-case e ,form (error e))) (terpri)))
(require 'cl-lib)

(defvar depth 0)
(defvar trail nil)
(defvar unset)
(define-error 'deep-error "Deep error")
(define-error 'deeper-error "Deeper error" 'deep-error)

(defun note (x) (setq trail (cons x trail)) x)
(defun current () depth)
(defun report () (list (current) (nreverse trail)))
(defun dive (n how)
  (let ((depth (1+ depth)))
    (note (current))
    (unwind-protect
        (cond ((> n 0) (dive (1- n) how))
              ((eq how 'throw) (throw 'out (list 'thrown (current))))
              ((eq how 'error) (error "at depth %d" (current)))
              ((eq how 'signal) (signal 'deeper-error (list (current))))
              (t (list 'returned (current))))
      (note (list 'leave (current))))))

(defun run (how)
  (let* ((trail nil)
         (result (catch 'out
                   (condition-case e (dive 3 how)
                     (deep-error (list 'deep (cdr e) (current)))
                     (error (list 'plain (cadr e) (current)))))))
    (list result (current) (reverse trail))))

(nlw-test (run 'return))
(nlw-test (run 'throw))
(nlw-test (run 'error))
(nlw-test (run 'signal))
(nlw-test depth)

;; A cleanup that exits replaces the exit under way.
(nlw-test (catch 'a (unwind-protect (throw 'a 1) (throw 'a 2))))
(nlw-test (condition-case e
              (unwind-protect (error "first") (error "second"))
            (error e)))
(nlw-test (catch 'a
            (condition-case nil
                (unwind-protect (error "x") (throw 'a 'from-cleanup))
              (error 'handled))))
(nlw-test (catch 'a (catch 'b (unwind-protect (throw 'a 1) (note 'b-passed)))))
(nlw-test (catch 'a
            (unwind-protect (catch 'b (throw 'b 'inner))
              (note 'after-inner))))
;; A catch left by an error no longer catches.
(nlw-test (progn (ignore-errors (catch 'gone (error "out")))
                 (throw 'gone 1)))
(nlw-test (let ((r (condition-case nil (catch 'x (dive 1 'error)) (error 'e))))
            (list r depth (condition-case e (throw 'x 1) (no-catch e)))))

;; Special variables as parameters and as the handler's variable.
(defvar param 'global)
(defun peek () param)
(defun with-param (param) (peek))
(defun set-param (param) (setq param 'changed) (peek))
(defvar err nil)
(defun seen () err)
(nlw-test (list (with-param 'bound) (peek)))
(nlw-test (list (set-param 'x) param))
(nlw-test (condition-case err (error "boom") (error (seen))))
(nlw-test err)
(nlw-test (funcall (lambda (param) (peek)) 7))
(nlw-test (mapcar #'with-param '(1 2)))
(defun rebind (param) (list (let ((param 2)) (list param (peek))) param (peek)))
(nlw-test (rebind 1))

;; Voidness is restored, and closures do not capture dynamic bindings.
(nlw-test (list (boundp 'unset) (let ((unset 1)) (boundp 'unset)) (boundp 'unset)))
(nlw-test (let ((f (let ((param 'at-creation)) (lambda () param))))
            (let ((param 'at-call)) (funcall f))))
(nlw-test (let ((depth 10)) (setq depth 11) (list (current) (let ((depth 12)) (current)) (current))))
(nlw-test (let ((depth 5)) (catch 'out (let ((depth 6)) (throw 'out (current))))))

;; Exits through higher-order functions.
(nlw-test (catch 'found (mapc (lambda (x) (if (> x 2) (throw 'found x))) '(1 2 3 4)) 'none))
(nlw-test (catch 'found
            (let ((h (make-hash-table)))
              (puthash 1 2 h)
              (maphash (lambda (k v) (throw 'found (+ k v))) h))))
(nlw-test (condition-case e (mapcar (lambda (x) (/ 1 x)) '(1 0)) (arith-error e)))
(nlw-test (let ((i 0) (n 0))
            (while (< i 2000)
              (setq n (+ n (condition-case nil (progn (catch 'out (dive 2 (if (= (% i 2) 0) 'error 'throw))) 1)
                             (error 2))))
              (setq i (1+ i)))
            (list n depth)))
