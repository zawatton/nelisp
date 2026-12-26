;;; par-cxman4-read-kbd-macro.el --- Keyboard macro parser parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1 (list (key-description (read-kbd-macro "C-x C-f"))
             (key-description (read-kbd-macro ""))
             (cxman4-capture-call #'read-kbd-macro 17)))
(terpri)
