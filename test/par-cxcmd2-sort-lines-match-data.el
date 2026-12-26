;;; par-cxcmd2-sort-lines-match-data.el --- sorter match data
;;; -*- lexical-binding: t; -*-
(when (featurep 'nelisp-emacs)
  (defvar emacs-buffer-builtins--edit-gate [])
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop.el"
                               (file-name-directory load-file-name)))
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop-builtins.el"
                               (file-name-directory load-file-name)))
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-edit-builtins.el"
                               (file-name-directory load-file-name))))
(with-temp-buffer
  (insert "gamma\nalpha\nbeta\n")
  (goto-char (point-min))
  (push-mark (point-max) t t)
  (setq mark-active t)
  (set-match-data nil)
  (call-interactively 'sort-lines)
  (prin1 (match-data))
  (terpri))
(require 'ert)
(ert-deftest par-cxcmd2-sort-lines-preserves-match-data ()
  (with-temp-buffer
    (insert "gamma\nalpha\nbeta\n")
    (goto-char (point-min))
    (push-mark (point-max) t t)
    (setq mark-active t)
    (set-match-data nil)
    (call-interactively 'sort-lines)
    (should (null (match-data)))))
