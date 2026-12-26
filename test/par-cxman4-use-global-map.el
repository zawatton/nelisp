;;; par-cxman4-use-global-map.el --- Global map selection parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1
 (let ((original (current-global-map))
       (map (make-sparse-keymap)))
   (unwind-protect
       (list (progn (use-global-map map) (eq (current-global-map) map))
             (progn (use-global-map original) (eq (current-global-map) original))
             (cxman4-capture-call #'use-global-map 17))
     (use-global-map original))))
(terpri)
