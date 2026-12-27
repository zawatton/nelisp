;; -*- lexical-binding: t; -*-
(defun par-cxcmd1--load-owner (relative marker symbol)
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name relative (file-name-directory load-file-name)))
    (goto-char (point-min))
    (search-forward marker)
    (goto-char (match-beginning 0))
    (let ((form (read (current-buffer))))
      (when (fboundp symbol) (fmakunbound symbol))
      (eval form t))))
(require 'project)
(require 'text-mode)
(define-key text-mode-map [?a] 'ignore)
(unless (subr-primitive-p (symbol-function 'call-interactively))
  (let ((inhibit-message t))
    (load (expand-file-name "../scripts/nemacs-runtime-dump-reinit.el"
                            (file-name-directory load-file-name)) nil t t))
  (nemacs-runtime-dump-reinit--relocate-tree)
  (nemacs-runtime-dump-reinit--reset-project-list-file)
  (par-cxcmd1--load-owner
   "../packages/emacs-lib-core/src/files-standalone-buffer.el"
   "(defun files--write-region-1" 'files--write-region-1)
  (par-cxcmd1--load-owner
   "../packages/emacs-lib-core/src/files-standalone-buffer.el"
   "(defun write-region" 'write-region))
(let ((tmp (make-temp-file "cxcmd1-project-" t)))
  (unwind-protect
      (progn
        (setq project-list-file (expand-file-name "projects.eld" tmp))
        (setenv "COMMAND_SWEEP_CHILD" "project-switch-to-buffer")
        (setenv "COMMAND_SWEEP_MODE" "text-mode")
        (setenv "COMMAND_SWEEP_TEXT" "alpha beta\ngamma delta\n")
        (load (expand-file-name "../tools/ai/command-sweep.el"
                                (file-name-directory load-file-name)) nil t)
        (command-sweep-main))
    (delete-directory tmp t)))
