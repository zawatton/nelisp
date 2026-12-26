;;; par-cxman4-controlling-tty-p.el --- TTY predicate parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1 (list (controlling-tty-p)
             (controlling-tty-p nil)
             (cxman4-capture-call #'controlling-tty-p nil nil)))
(terpri)
