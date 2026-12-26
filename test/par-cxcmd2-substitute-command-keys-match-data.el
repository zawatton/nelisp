;;; par-cxcmd2-substitute-command-keys-match-data.el --- substitution match data
;;; -*- lexical-binding: t; -*-
(load-file (expand-file-name "../tools/ai/command-sweep-cxcmd2.el"
                             (file-name-directory load-file-name)))
(dolist (command '("add-file-local-variable"
                   "add-file-local-variable-prop-line"
                   "allout-outlinify-sticky"))
  (cxcmd2-run command))
(require 'ert)
(ert-deftest par-cxcmd2-substitute-command-keys-returns-text ()
  (should (stringp (substitute-command-keys "Use \\[normal-mode]"))))
