;;; par-cxman4-read-character-input.el --- Read character input parity -*- lexical-binding: t; -*-
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (dolist (spec
             '(("../packages/emacs-lib-core/src/emacs-command-loop-builtins.el"
                "(defun read-char ")
               ("../packages/emacs-lib-core/src/emacs-cc-read-character-1.el"
                "(defun emacs-cc-read-character-1--read-exclusive ")))
      (with-temp-buffer
        (insert-file-contents
         (expand-file-name (car spec) (file-name-directory test-file)))
        (goto-char (point-min))
        (search-forward (cadr spec))
        (backward-char (length (cadr spec)))
        (eval (read (current-buffer)))))))
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(defun cxman4-with-unread (function character &rest arguments)
  (let ((unread-command-events (list character)))
    (apply function arguments)))
(dolist (value
         (list
          (cxman4-with-unread #'read-char ?a)
          (cxman4-with-unread #'read-char ?λ)
          (let ((unread-command-events '(?x)))
            (cxman4-capture-call #'read-char 42))
          (cxman4-with-unread #'read-char-exclusive ?a)
          (cxman4-with-unread #'read-char-exclusive ?λ)
          (let ((unread-command-events '(?x)))
            (cxman4-capture-call #'read-char-exclusive 42))
          (let ((inhibit-message t)) (cxman4-with-unread #'read-key ?a))
          (let ((inhibit-message t)) (cxman4-with-unread #'read-key ?λ))
          (cxman4-capture-call #'read-key nil nil nil nil)))
  (prin1 value) (terpri))
