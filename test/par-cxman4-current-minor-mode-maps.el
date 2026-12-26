;;; par-cxman4-current-minor-mode-maps.el --- Current minor map parity -*- lexical-binding: t; -*-
(defvar cxman4-test-minor-mode nil)
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((map (make-sparse-keymap))
      (minor-mode-map-alist nil)
      (minor-mode-overriding-map-alist nil))
  (setq minor-mode-map-alist '((cxman4-test-minor-mode . map)))
  (dolist (value
           (list
            (current-minor-mode-maps)
            (let ((cxman4-test-minor-mode t))
              (and (= (length (current-minor-mode-maps)) 1) t))
            (cxman4-capture-call #'current-minor-mode-maps nil)))
    (prin1 value) (terpri)))
