;;; par-cxcmd2-bovine-grammar-mode.el --- source library lookup
;;; -*- lexical-binding: t; -*-
(load-file (expand-file-name "../tools/ai/command-sweep-cxcmd2.el" (file-name-directory load-file-name)))
(with-current-buffer (get-buffer-create "*cxcmd2*")
  (cxcmd2-run "bovine-grammar-mode"))
(require 'ert)
(ert-deftest par-cxcmd2-bovine-grammar-mode-is-interactive ()
  (should (commandp 'bovine-grammar-mode)))
