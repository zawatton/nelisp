;;; -*- lexical-binding: t; -*-
(load-file (expand-file-name "../tools/ai/command-sweep-cxcmd2.el"
                             (file-name-directory load-file-name)))
(cxcmd2-run "authinfo-mode")
(require 'ert)
(ert-deftest par-cxcmd2-authinfo-mode-is-interactive ()
  (should (commandp 'authinfo-mode)))
