;;; par-cxman4-normal-mode.el --- Automatic mode selection parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1 (list
        (with-temp-buffer (insert "ordinary text") (normal-mode) major-mode)
        (with-temp-buffer (insert ";; -*- mode: text -*-\n")
          (normal-mode) major-mode)
        (cxman4-capture-call #'normal-mode nil nil)))
(terpri)
