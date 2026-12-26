;;; par-cxman4-commands.el --- Command manual pure event parity -*- lexical-binding: t; -*-
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents (expand-file-name "../packages/emacs-lib-core/src/emacs-cc-input-state-1.el" (file-name-directory test-file)))
      (search-forward "(defun insert-special-event (&rest arguments)")
      (backward-char (length "(defun insert-special-event (&rest arguments)"))
      (eval (read (current-buffer))))))



(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents (expand-file-name "../packages/emacs-lib-core/src/emacs-keymap-builtins.el" (file-name-directory test-file)))
      (dolist (definition '("(defun emacs-keymap-builtins--event-modifiers-impl (event)" "(defun event-modifiers (&rest arguments)" "(defun emacs-keymap-builtins--event-basic-type-impl (event)" "(defun event-basic-type (&rest arguments)"))
        (goto-char (point-min))
        (search-forward definition)
        (backward-char (length definition))
        (eval (read (current-buffer)))))))

(prin1 (list (event-modifiers ?a)
             (event-modifiers (event-convert-list '(control ?a)))
             (event-modifiers ?λ)
             (condition-case err (event-modifiers)
               (error (list (car err) (cdr err))))))
(terpri)

(prin1 (list (event-basic-type ?a)
             (event-basic-type (event-convert-list '(control ?a)))
             (event-basic-type ?λ)
             (condition-case err (event-basic-type)
               (error (list (car err) (cdr err))))))
(terpri)

(prin1 (list (insert-special-event '(sleep-event pre-sleep))
             (insert-special-event '(sleep-event post-wake))
             (condition-case err (insert-special-event)
               (error (list (car err) (cdr err))))))
(terpri)
