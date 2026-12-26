;;; par-cxman4-file-name-handlers.el --- File handler parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(dolist (value
         (list
          (null (find-file-name-handler "/tmp/cxman4" 'insert-file-contents))
          (null (find-file-name-handler "relative" 'insert-file-contents))
          (cxman4-capture-call #'find-file-name-handler 1)
          (string= (substitute-in-file-name "$HOME") (getenv "HOME"))
          (substitute-in-file-name "$CXMAN4_UNSET")
          (cxman4-capture-call #'substitute-in-file-name 1)
          (unhandled-file-name-directory "/tmp/cxman4")
          (unhandled-file-name-directory "relative")
          (cxman4-capture-call #'unhandled-file-name-directory 1)))
  (prin1 value) (terpri))
