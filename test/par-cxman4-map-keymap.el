;;; par-cxman4-map-keymap.el --- Keymap iteration parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((map (make-sparse-keymap)) bindings)
  (define-key map "a" #'ignore)
  (define-key map "b" #'next-line)
  (map-keymap (lambda (event binding) (push (cons event binding) bindings)) map)
  (prin1 (list (sort bindings (lambda (a b) (< (car a) (car b))))
               (map-keymap #'ignore (make-sparse-keymap))
               (cxman4-capture-call #'map-keymap #'ignore nil))))
(terpri)
