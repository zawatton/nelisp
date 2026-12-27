;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-buffer-p)
  (fmakunbound 'called-interactively-p)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-subr-extras.el"
                               (file-name-directory load-file-name)))
  (fmakunbound 'funcall-interactively)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop.el"
                               (file-name-directory load-file-name)))
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop-builtins.el"
                               (file-name-directory load-file-name)))
  (let ((file (expand-file-name "../packages/emacs-lib-core/src/emacs-edit-builtins.el"
                                (file-name-directory load-file-name))))
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (search-forward "(defun cua-selection-mode")
      (goto-char (match-beginning 0))
      (eval (read (current-buffer)) t))))
(load (expand-file-name "../tools/ai/command-sweep.el"
                        (file-name-directory load-file-name)) nil t)
(setenv "COMMAND_SWEEP_CHILD" "cua-selection-mode")
(command-sweep-main)
