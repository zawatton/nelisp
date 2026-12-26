;;; par-cxcmd2-interactive-spec.el --- interactive parser preserves match data
;;; -*- lexical-binding: t; -*-
(when (featurep 'nelisp-emacs)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop.el"
                               (file-name-directory load-file-name))))
(with-temp-buffer
  (insert "ab")
  (goto-char 1)
  (push-mark 3 t t)
  (setq mark-active t)
  (set-match-data nil)
  (defun par-cxcmd2-interactive-probe (&optional prefix beg end)
    (interactive "P\nr"))
  (call-interactively 'par-cxcmd2-interactive-probe)
  (prin1 (match-data))
  (terpri))
(require 'ert)
(ert-deftest par-cxcmd2-interactive-spec-preserves-match-data ()
  (with-temp-buffer
    (insert "ab")
    (goto-char 1)
    (push-mark 3 t t)
    (setq mark-active t)
    (set-match-data nil)
    (call-interactively 'par-cxcmd2-interactive-probe)
    (should (null (match-data)))))
