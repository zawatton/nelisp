;;; par-cxman4-bindat-ip-to-string.el --- Bindat IP formatting parity -*- lexical-binding: t; -*-
(require 'bindat)
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1 (list (bindat-ip-to-string [127 0 0 1])
             (bindat-ip-to-string [0 0 0 0])
             (cxman4-capture-call #'bindat-ip-to-string)))
(terpri)
