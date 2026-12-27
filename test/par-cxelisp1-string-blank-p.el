;;; par-cxelisp1-string-blank-p.el --- string-blank-p parity -*- lexical-binding: t; -*-
(require 'subr-x)
(defun cxelisp-string-blank-call (string)
  (condition-case err (list 'ok (string-blank-p string))
    (error (list 'error (car err) (cdr err)))))
(dolist (value '("" " " "\t" "\n" "\r" " \t\n\r" "x" " x " "λ" " " (unibyte-string 32 9 13 10) 17))
  (let ((string (eval value t)))
    (prin1 (list value (cxelisp-string-blank-call string)))
    (terpri)))
