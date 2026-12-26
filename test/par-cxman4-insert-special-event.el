;;; par-cxman4-insert-special-event.el --- Special event parity -*- lexical-binding: t; -*-
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "../packages/emacs-lib-core/src/emacs-cc-input-state-1.el"
                         (file-name-directory test-file)))
      (goto-char (point-min))
      (search-forward "(defun insert-special-event ")
      (backward-char (length "(defun insert-special-event "))
      (eval (read (current-buffer))))))
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(keymap-set special-event-map "<sleep-event>" #'ignore)
(dolist (value
         (list (insert-special-event '(sleep-event pre-sleep))
               (insert-special-event '(sleep-event post-wake))
               (cxman4-capture-call #'insert-special-event 42)))
  (prin1 value) (terpri))
