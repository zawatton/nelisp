;;; par-cxman4-command-entry.el --- Command entry parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(dolist (value
         (list
          (funcall-interactively #'+ 2 3)
          (funcall-interactively #'list)
          (cxman4-capture-call #'funcall-interactively 1)
          (this-command-keys)
          (this-command-keys-vector)
          (cxman4-capture-call #'this-command-keys 1)
          (clear-this-command-keys)
          (cxman4-capture-call #'clear-this-command-keys 1)
          (this-command-keys)))
  (prin1 value)
  (terpri))
