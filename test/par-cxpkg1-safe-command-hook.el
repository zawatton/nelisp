;;; -*- lexical-binding: t; -*-
(defvar par-cxpkg1-safe-hook-ran nil)
(defun par-cxpkg1-safe-hook-bad () (error "fixture hook error"))
(defun par-cxpkg1-safe-hook-good () (setq par-cxpkg1-safe-hook-ran t))
(with-temp-buffer
  (let ((post-command-hook
         '(par-cxpkg1-safe-hook-bad par-cxpkg1-safe-hook-good))
        (par-cxpkg1-safe-hook-ran nil)
        (inhibit-message t))
    (execute-kbd-macro "x")
    (prin1 (list (buffer-string) par-cxpkg1-safe-hook-ran
                 (memq 'par-cxpkg1-safe-hook-bad post-command-hook)))
    (terpri)))
