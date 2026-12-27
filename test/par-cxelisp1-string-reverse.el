;;; par-cxelisp1-string-reverse.el --- string-reverse parity -*- lexical-binding: t; -*-
(require 'subr-x)
(defun cxelisp-string-reverse-call (value)
  (condition-case err (list 'ok (string-reverse value))
    (error (list 'error (car err) (cdr err)))))
(dolist (value (list "" "a" "abc" "λé" "é" "🇺🇸" (unibyte-string 65 66 67)
                    nil (list 1 2 3) [a b c] 17))
  (prin1 (list value (cxelisp-string-reverse-call value)))
  (terpri))
