;;; par-cxman4-abbrev-prefix-mark.el --- Abbrev prefix mark parity -*- lexical-binding: t; -*-
(require 'abbrev)
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(dolist (value
         (list
          (with-temp-buffer (abbrev-prefix-mark t) (buffer-string))
          (with-temp-buffer (insert "pre") (goto-char (point-max))
            (abbrev-prefix-mark t) (buffer-string))
          (cxman4-capture-call #'abbrev-prefix-mark t t)))
  (prin1 value) (terpri))
