;;; par-cxelisp1-string-clean-whitespace.el --- string-clean-whitespace parity -*- lexical-binding: t; -*-
(require 'subr-x)
(defun cxelisp-clean-whitespace-call (value)
  (condition-case err (list 'ok (string-clean-whitespace value))
    (error (list 'error (car err) (cdr err)))))
(dolist (value '("" " " "  a  b  " "\ta\tb\t" "a\nb" "\r\n a \r\n" " a\t\nb \t c "
                 "λ  x\ny" "a b" (unibyte-string 32 97 9 98 32) 17 nil))
  (prin1 (list value (cxelisp-clean-whitespace-call (eval value t))))
  (terpri))
