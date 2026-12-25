;;; par-eval-callee-mode.el --- Callee mode across dynamic eval -*- lexical-binding: t; -*-

(require 'bytecomp)
(load (expand-file-name "fixtures/eval-callee-dynamic.el"
                        (file-name-directory load-file-name)) nil t t)
(defvar ecm-special 'global)
(defvar ecm-seen nil)
(defmacro ecm-mode () (list 'quote lexical-binding))
(defmacro ecm-outer () '(ecm-mode))
(defun ecm-row (name value) (prin1 (list name value)) (terpri))
(defun ecm-lexical (ecm-arg)
  (list ecm-arg (boundp 'ecm-arg) lexical-binding
        (ecm-mode) (eval '(ecm-mode)) (eval '(ecm-mode) t)))
(defun ecm-special-param (ecm-special)
  (list ecm-special (symbol-value 'ecm-special)))
(defun ecm-declared ()
  (defvar ecm-only)
  (let ((ecm-only 'local))
    (list ecm-only (symbol-value 'ecm-only))))
(defun ecm-leaf (action)
  (unwind-protect
      (cond ((eq action 'throw) (throw 'ecm-out (ecm-mode)))
            ((eq action 'signal) (error "ecm signal"))
            ((eq action 'quit) (signal 'quit nil))
            (t (list (ecm-mode) (eval '(ecm-mode)))))
    (push (list 'cleanup (ecm-mode) (eval '(ecm-mode))) ecm-seen)))
(defun ecm-tail (action) (ecm-leaf action))
(defun ecm-nested ()
  (eval '(funcall (function (lambda () (ecm-tail 'throw)))) nil))

;; Compile one lexical and one dynamic definition with GNU's byte compiler.
(defalias 'ecm-byte-lexical (byte-compile (lambda (x) (ecm-lexical x))))
(defalias 'ecm-byte-dynamic
  (let ((lexical-binding nil))
    (byte-compile '(lambda (ecm-dyn) (symbol-value 'ecm-dyn)))))
(eval '(defun ecm-dynamic (ecm-dyn)
         (list ecm-dyn (symbol-value 'ecm-dyn)
               (eval '(ecm-mode)) (ecm-mode))) nil)
(eval '(defun ecm-dynamic-special (ecm-special)
         (list ecm-special (symbol-value 'ecm-special))) nil)
(when (fboundp 'nelisp--fx-register)
  (dolist (name '(ecm-lexical ecm-special-param ecm-declared ecm-tail ecm-leaf))
    (nelisp--fx-register name)))

(ecm-row 'lexical
         (eval '(list (ecm-lexical 11) (funcall #'ecm-lexical 12)
                      (apply #'ecm-lexical '(13)) (ecm-byte-lexical 14)) nil))
(ecm-row 'dynamic
         (eval '(list (ecm-dynamic 21) (funcall #'ecm-dynamic 22)
                      (apply #'ecm-dynamic '(23))
                      (funcall '(lambda (ecm-dyn) (symbol-value 'ecm-dyn)) 24)
                      (ecm-byte-dynamic 25) (ecm-dynamic-file 26)) nil))
(ecm-row 'specials
         (eval '(list (ecm-special-param 'parameter)
                      (ecm-dynamic-special 'parameter)
                      (ecm-declared) ecm-special (boundp 'ecm-only)) nil))
(ecm-row 'macro-modes
         (list (eval '(ecm-outer) nil) (eval '(ecm-outer) t)
               (let ((lexical-binding nil)) (macroexpand '(ecm-outer)))
               (let ((lexical-binding t)) (macroexpand '(ecm-outer)))))
(ecm-row 'created-closures
         (list (funcall (eval '(lambda (ecm-created)
                                (list ecm-created (symbol-value 'ecm-created)
                                      (ecm-mode))) nil) 31)
               (eval '(funcall (eval '(let ((x 32)) (lambda () x)) t)) nil)))
(dolist (action '(normal signal throw quit))
  (setq ecm-seen nil)
  (ecm-row action
           (list
            (eval (list 'condition-case nil
                        (list 'catch (list 'quote 'ecm-out)
                              (list 'ecm-tail (list 'quote action)))
                        '(error 'caught-error) '(quit 'caught-quit)) nil)
            ecm-seen lexical-binding (eval '(ecm-mode) nil))))
(setq ecm-seen nil)
(ecm-row 'nested-throw
         (list (eval '(catch 'ecm-out (ecm-nested)) nil)
               ecm-seen (eval '(ecm-mode) nil) lexical-binding))
(ecm-row 'binding-errors
         (eval '(list (condition-case nil (ecm-special-param) (error 'arity))
                      (condition-case nil (ecm-byte-lexical) (error 'byte-arity))
                      (condition-case nil
                          (funcall '(lambda (ecm-first t) nil) 1 2)
                        (error 'constant))
                      (boundp 'ecm-first) (ecm-mode)) nil))

;; GNU's debug-on-exit replaces the result; inspect mode in the callback.
(defun ecm-debug-leaf () (backtrace-debug 0 t 'ecm-debug-leaf) 'value)
(ecm-row 'debugger
         (let ((debugger (lambda (event value)
                           (list event value (eval '(ecm-mode)) lexical-binding))))
           (list (eval '(ecm-debug-leaf) nil) (eval '(ecm-mode) nil))))
(defun ecm-backtrace (ecm-backtrace-arg)
  (let ((i 0) found frame)
    (while (and (not found) (setq frame (backtrace-frame i)))
      (if (eq (nth 1 frame) 'ecm-backtrace) (setq found frame))
      (setq i (1+ i)))
    (list found ecm-backtrace-arg (ecm-mode))))
(ecm-row 'backtrace (eval '(ecm-backtrace 41) nil))
(defun ecm-frame-inspect ()
  (list (cdr (assq 'ecm-frame-arg (backtrace--locals 1 'ecm-frame-inspect)))
        (backtrace-eval '(ecm-mode) 1 'ecm-frame-inspect)))
(defun ecm-frame-leaf (ecm-frame-arg) (ecm-frame-inspect))
(ecm-row 'frame-context
         (list (eval '(ecm-frame-leaf 43) nil)
               (eval '(ecm-frame-leaf 44) t)))
