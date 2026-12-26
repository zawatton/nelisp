;;; par-cxman4-execute-kbd-macro.el --- Keyboard macro parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(with-temp-buffer
  (dolist (value
           (list
            (progn (execute-kbd-macro [?x]) (buffer-string))
            (progn (execute-kbd-macro []) (buffer-size))
            (cxman4-capture-call #'execute-kbd-macro 42)))
    (prin1 value) (terpri)))
