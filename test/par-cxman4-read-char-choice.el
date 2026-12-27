;;; par-cxman4-read-char-choice.el --- Character choice parity -*- lexical-binding: t; -*-
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name
        "../packages/emacs-lib-core/src/emacs-minibuffer-builtins.el"
        (file-name-directory test-file)))
      (goto-char (point-min))
      (search-forward "(defvar emacs-minibuffer-builtins--original-read-char-choice")
      (backward-char
       (length "(defvar emacs-minibuffer-builtins--original-read-char-choice"))
      (eval (read (current-buffer)) t)
      (search-forward "(defun read-char-choice (&rest arguments)")
      (backward-char
       (length "(defun read-char-choice (&rest arguments)"))
      (eval (read (current-buffer)) t))))
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(defun cxman4-read-choice (event choices)
  (let ((unread-command-events (list event))
        (read-char-choice-use-read-key t)
        (original (symbol-function 'read-key)))
    (unwind-protect
        (progn
          (fset 'read-key (lambda (&rest _) (pop unread-command-events)))
          (read-char-choice "Pick" choices))
      (fset 'read-key original))))
(prin1 (cxman4-read-choice 97 '(97 98)))
(terpri)
(prin1 (cxman4-read-choice 955 '(955)))
(terpri)
(prin1 (cxman4-capture-call #'read-char-choice "Pick"))
(terpri)
