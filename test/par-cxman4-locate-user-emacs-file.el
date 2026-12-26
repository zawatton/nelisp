;;; par-cxman4-locate-user-emacs-file.el --- User Emacs path parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(dolist (value
         (list
          (stringp (locate-user-emacs-file "cxman4"))
          (stringp (locate-user-emacs-file ""))
          (cxman4-capture-call #'locate-user-emacs-file 42)))
  (prin1 value) (terpri))
