;;; par-cxcmd2-apropos-value-small-obarray.el --- bounded value search
;;; -*- lexical-binding: t; -*-
(load-file (expand-file-name "../tools/ai/command-sweep-cxcmd2.el"
                             (file-name-directory load-file-name)))
(cxcmd2-run "apropos-value")
(require 'ert)
(ert-deftest par-cxcmd2-apropos-value-is-interactive ()
  (should (commandp 'apropos-value)))
