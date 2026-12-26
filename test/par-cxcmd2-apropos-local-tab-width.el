;;; -*- lexical-binding: t; -*-
(when (featurep 'nelisp-emacs)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-subr-extras.el"
                               (file-name-directory load-file-name))))
(require 'apropos)
(with-temp-buffer
  (setq-local tab-width 8)
  (apropos-local-variable "tab-width" (current-buffer))
  (with-current-buffer "*Apropos*"
    (prin1 (buffer-string))
    (terpri)))
(require 'ert)
(ert-deftest par-cxcmd2-apropos-local-variable-uses-gnu-tab-width-doc ()
  (with-temp-buffer
    (setq-local tab-width 8)
    (apropos-local-variable "tab-width" (current-buffer))
    (with-current-buffer "*Apropos*"
      (should (string-match-p "Distance between tab stops" (buffer-string))))))
