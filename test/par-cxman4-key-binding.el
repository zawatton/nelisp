;;; par-cxman4-key-binding.el --- Key binding lookup parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1
 (let ((map (make-sparse-keymap)))
   (define-key map (kbd "C-c a") 'ignore)
   (list (key-binding (kbd "C-c a") nil nil map)
         (key-binding (kbd "C-c z") nil nil map)
         (cxman4-capture-call #'key-binding 17 nil nil map))))
(terpri)
