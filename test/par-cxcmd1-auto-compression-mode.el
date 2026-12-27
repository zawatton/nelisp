;; -*- lexical-binding: t; -*-
(defun par-cxcmd1--reload-match-runtime ()
  (let ((file (expand-file-name "../packages/emacs-lib-core/src/emacs-stub.el"
                                (file-name-directory load-file-name)))
        (form nil))
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (when (search-forward "(defmacro save-match-data" nil t)
        (goto-char (match-beginning 0))
        (setq form (read (current-buffer)))))
    (fmakunbound 'save-match-data)
    (eval form t))
  (fmakunbound 'called-interactively-p)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-subr-extras.el"
                               (file-name-directory load-file-name)))
  (fmakunbound 'funcall-interactively)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop.el"
                               (file-name-directory load-file-name)))
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop-builtins.el"
                               (file-name-directory load-file-name))))
(when (fboundp 'nelisp-ec-buffer-p) (par-cxcmd1--reload-match-runtime))
(load (expand-file-name "../tools/ai/command-sweep.el"
                        (file-name-directory load-file-name)) nil t)
(setenv "COMMAND_SWEEP_CHILD" "auto-compression-mode")
(set-match-data nil)
(command-sweep-main)
