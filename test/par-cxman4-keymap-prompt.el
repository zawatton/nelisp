;;; par-cxman4-keymap-prompt.el --- Keymap prompt parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1 (list (keymap-prompt (make-sparse-keymap "Prompt"))
             (keymap-prompt nil)
             (cxman4-capture-call #'keymap-prompt 17)))
(terpri)
