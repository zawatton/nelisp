;;; par-defalias-bookkeeping.el --- Definition hooks and advice -*- lexical-binding: t; -*-

(require 'nadvice)
(defvar par-dfa-hook-log nil)
(put 'par-dfa-hooked 'defalias-fset-function
     (lambda (name definition)
       (push name par-dfa-hook-log)
       (fset name definition)))
(advice-add 'par-dfa-advised :filter-return (lambda (value) (* value 2)))
(let ((definition (byte-compile '(lambda (n) (1+ n)))))
  (eval (list 'defalias ''par-dfa-advised (list 'quote definition)) t))
(eval '(defalias 'par-dfa-hooked #'par-dfa-advised) t)
(defalias 'par-dfa-plain (byte-compile '(lambda (n) "Plain definition." (+ n 3))))
(prin1 (list (par-dfa-advised 3) (par-dfa-hooked 3)
             (par-dfa-plain 3) par-dfa-hook-log
             (car (split-string (documentation 'par-dfa-plain) "\n"))))
(terpri)

;; A definition hook may install a different kind of object.
(put 'par-dfa-macro 'defalias-fset-function
     (lambda (name _definition)
       (fset name (cons 'macro (lambda (form) (list 'quote form))))))
(eval '(defalias 'par-dfa-macro #'par-dfa-plain) t)
(eval '(defalias 'par-dfa-macro-alias 'par-dfa-macro) t)
(prin1 (list (macrop 'par-dfa-plain)
             (macrop 'par-dfa-macro-alias)
             (eval '(par-dfa-macro-alias absent) t)))
(terpri)
