;;; par-cxman4-global-key-binding.el --- Global key lookup parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1 (list (global-key-binding (kbd "C-a"))
             (global-key-binding [f24])
             (keymapp (global-key-binding (kbd "C-x")))
             (cxman4-capture-call #'global-key-binding 17)))
(terpri)
