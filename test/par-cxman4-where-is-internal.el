;;; par-cxman4-where-is-internal.el --- Key search parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((map (make-sparse-keymap)))
  (define-key map "a" #'ignore)
  (prin1 (list (key-description (where-is-internal 'ignore map t))
               (where-is-internal 'cxman4-not-bound map)
               (cxman4-capture-call #'where-is-internal 'ignore 17))))
(terpri)
