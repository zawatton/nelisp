;;; par-cxman4-start-process-shell-command.el --- shell process wrapper parity -*- lexical-binding: t; -*-
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "../packages/emacs-lib-core/src/emacs-process-builtins.el"
                         (file-name-directory test-file)))
      (goto-char (point-min))
      (search-forward
       "(defvar emacs-process-builtins--original-start-process-shell-command")
      (backward-char
       (length "(defvar emacs-process-builtins--original-start-process-shell-command"))
      (eval (read (current-buffer)) t)
      (search-forward "(defun start-process-shell-command (&rest arguments)")
      (backward-char (length "(defun start-process-shell-command (&rest arguments)"))
      (eval (read (current-buffer)) t))))
(defun cxman4-start-shell-capture (&rest args)
  (condition-case err (apply #'start-process-shell-command args)
    (error (list (car err) (cdr err)))))
(let ((original (symbol-function 'start-process))
      (shell-file-name "sh")
      (shell-command-switch "-c")
      observed)
  (unwind-protect
      (progn
        (fset 'start-process (lambda (&rest args) (setq observed args) 'stub-process))
        (let ((normal (start-process-shell-command "cmd" nil "echo hi")))
          (setq observed nil)
          (let ((edge (start-process-shell-command "empty" nil ""))
                (edge-args observed))
            (prin1 (list normal (list "cmd" nil "sh" "-c" "echo hi")
                         edge edge-args
                         (cxman4-start-shell-capture "name" nil)))
            (terpri))))
    (fset 'start-process original)))
