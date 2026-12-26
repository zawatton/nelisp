;;; par-cxman4-local-key-binding.el --- Local key lookup parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(with-temp-buffer
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-a") #'ignore)
    (use-local-map map)
    (prin1 (list (local-key-binding (kbd "C-a"))
                 (local-key-binding [f24])
                 (cxman4-capture-call #'local-key-binding 17))))
  (terpri))
