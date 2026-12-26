;;; par-cxman4-event-modifiers.el --- Event modifier parity -*- lexical-binding: t; -*-
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "../packages/emacs-lib-core/src/emacs-keymap-builtins.el"
                         (file-name-directory test-file)))
      (goto-char (point-min))
      (search-forward "(defun emacs-keymap-builtins--event-modifiers-impl (event)")
      (backward-char (length "(defun emacs-keymap-builtins--event-modifiers-impl (event)"))
      (eval (read (current-buffer)))
      (search-forward "(defun event-modifiers (&rest arguments)")
      (backward-char (length "(defun event-modifiers (&rest arguments)"))
      (eval (read (current-buffer))))))
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1 (list (event-modifiers 'f5)
             (event-modifiers 'M-S-f5)
             (event-modifiers ?\C-a)
             (event-modifiers "")
             (cxman4-capture-call #'event-modifiers 'M-f5 "extra")))
(terpri)
