;;; par-cxman4-file-modes-conversion.el --- symbolic mode parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1 (list
        (file-modes-number-to-symbolic #o755)
        (file-modes-number-to-symbolic #o4755 ?d)
        (cxman4-capture-call #'file-modes-number-to-symbolic "bad")
        (file-modes-symbolic-to-number "u=rw,go=r")
        (file-modes-symbolic-to-number "" #o777)
        (cxman4-capture-call #'file-modes-symbolic-to-number 17)))
(terpri)
