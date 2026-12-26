;;; par-cxman4-emacs-pid.el --- Emacs process id parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(dolist (value
         (list
          (integerp (emacs-pid))
          (> (emacs-pid) 0)
          (cxman4-capture-call #'emacs-pid 1)))
  (prin1 value) (terpri))
