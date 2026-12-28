;;; par-cxcmd2-align.el --- interactive align command parity ---
;;; -*- lexical-binding: t; -*-
(load-file (expand-file-name "../tools/ai/command-sweep-cxcmd2.el" (file-name-directory load-file-name)))
(with-current-buffer (get-buffer-create "*cxcmd2*")
  (cxcmd2-run "align-regexp"))
(require 'ert)
(ert-deftest par-cxcmd2-align-is-interactive ()
  (should (commandp 'align-regexp)))
