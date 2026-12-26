;;; par-cxman4-keymap-local-set.el --- Local key mutation parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(with-temp-buffer
  (use-local-map (make-sparse-keymap))
  (let ((key "C-c C-z"))
    (prin1 (list (keymap-local-set key #'ignore)
                 (eq (local-key-binding (kbd key)) #'ignore)
                 (keymap-local-set key nil)
                 (keymap-local-unset key)
                 (keymap-local-unset "C-c C-y")
                 (cxman4-capture-call #'keymap-local-set 17 #'ignore)
                 (cxman4-capture-call #'keymap-local-unset 17)))))
(terpri)
