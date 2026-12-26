;;; par-cxman4-listify-key-sequence.el --- Key sequence conversion parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1 (list (listify-key-sequence "ab")
             (listify-key-sequence [])
             (cxman4-capture-call #'listify-key-sequence 17)))
(terpri)
