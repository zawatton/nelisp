;;; par-cxman4-use-local-map.el --- Local map selection parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1
 (with-temp-buffer
   (let ((map (make-sparse-keymap)))
     (list (progn (use-local-map map) (eq (current-local-map) map))
           (progn (use-local-map nil) (current-local-map))
           (cxman4-capture-call #'use-local-map 17)))))
(terpri)
