;;; par-cxelisp1-string-chop-newline.el --- string-chop-newline parity -*- lexical-binding: t; -*-
(require 'subr-x)
(defun cxelisp-chop-newline-call (value)
  (condition-case err (list 'ok (string-chop-newline value))
    (error (list 'error (car err) (cdr err)))))
(dolist (value '("" "abc" "abc\n" "\n" "\n\n" "abc\r\n" "λ\n" "λ" "a\nb\n" (unibyte-string 97 10) 17 nil))
  (prin1 (list value (cxelisp-chop-newline-call (eval value t))))
  (terpri))
