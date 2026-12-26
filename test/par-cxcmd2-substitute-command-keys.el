
;;; par-cxcmd2-substitute-command-keys.el --- command key expansion
;;; -*- lexical-binding: t; -*-
(when (featurep 'nelisp-emacs)
  (load-file (expand-file-name "../packages/emacs-lib-bridges/src/nelisp-emacs-org-bridge.el"
                               (file-name-directory load-file-name))))
(prin1 (substring-no-properties (substitute-command-keys "Use \\[normal-mode] to continue")))
(terpri)
(require 'ert)
(ert-deftest par-cxcmd2-substitute-command-keys-expands-command ()
  (should-not (string-match-p "\\\\\\\\\\[normal-mode]"
                              (substitute-command-keys "Use \\[normal-mode] to continue"))))
