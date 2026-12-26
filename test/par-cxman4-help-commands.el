;;; par-cxman4-help-commands.el --- Help command substitution -*- lexical-binding: t; -*-
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents (expand-file-name "../lisp/nelisp-stdlib-misc.el" (file-name-directory test-file)))
      (search-forward "(defun substitute-command-keys (&rest arguments)")
      (backward-char (length "(defun substitute-command-keys (&rest arguments)"))
      (eval (read (current-buffer))))))



(prin1 (substitute-command-keys "Next: \[forward-char]"))
(terpri)
(prin1 (list (substitute-command-keys "plain text")
             (substitute-command-keys "\<global-map>\[forward-char]")))
(terpri)
(prin1 (list (condition-case err (substitute-command-keys)
               (error (list (car err) (cdr err))))
             (condition-case err (substitute-command-keys "x" t nil)
               (error (list (car err) (cdr err))))) )
(terpri)
