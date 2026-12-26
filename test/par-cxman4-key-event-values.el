;;; par-cxman4-key-event-values.el --- Key event value parity -*- lexical-binding: t; -*-

(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "../packages/emacs-lib-core/src/emacs-keymap-builtins.el"
                         (file-name-directory test-file)))
      (dolist (definition '("(defun emacs-keymap-builtins--event-basic-type-impl " "(defun emacs-keymap-builtins--event-modifiers-impl " "(defun event-basic-type " "(defun event-modifiers "))
        (goto-char (point-min))
        (search-forward definition)
        (backward-char (length definition))
        (eval (read (current-buffer)))))))
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1
 (list
  (list (prefix-numeric-value 4) (prefix-numeric-value nil)
        (cxman4-capture-call #'prefix-numeric-value "bad"))
  (list (event-basic-type ?a) (event-basic-type '(control ?a))
        (cxman4-capture-call #'event-basic-type "a"))
  (list (event-modifiers ?a) (event-modifiers '(control ?a))
        (cxman4-capture-call #'event-modifiers "a"))))
(terpri)
