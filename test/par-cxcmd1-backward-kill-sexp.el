;; -*- lexical-binding: t; -*-
(defun par-cxcmd1--reload-form (relative marker symbol)
  (let ((file (expand-file-name relative (file-name-directory load-file-name)))
        (form nil))
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (when (search-forward marker nil t)
        (goto-char (match-beginning 0))
        (setq form (read (current-buffer)))))
    (unless form (error "Definition not found: %s" symbol))
    (when (fboundp symbol) (fmakunbound symbol))
    (eval form t)))
(when (fboundp 'nelisp-ec-buffer-p)
  (par-cxcmd1--reload-form "../packages/emacs-lib-core/src/emacs-stub.el"
                           "(defmacro save-match-data" 'save-match-data)
  (fmakunbound 'called-interactively-p)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-subr-extras.el"
                               (file-name-directory load-file-name)))
  (fmakunbound 'funcall-interactively)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop.el"
                               (file-name-directory load-file-name)))
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop-builtins.el"
                               (file-name-directory load-file-name)))
  (par-cxcmd1--reload-form "../packages/emacs-lib-core/src/emacs-edit-builtins.el"
                           "(defun kill-sexp" 'kill-sexp))
(load (expand-file-name "../tools/ai/command-sweep.el"
                        (file-name-directory load-file-name)) nil t)
(setenv "COMMAND_SWEEP_CHILD" "backward-kill-sexp")
(setenv "COMMAND_SWEEP_MODE" "emacs-lisp-mode")
(setenv "COMMAND_SWEEP_TEXT" "(a b) c")
(setenv "COMMAND_SWEEP_POINT" "6")
(set-match-data nil)
(command-sweep-main)
