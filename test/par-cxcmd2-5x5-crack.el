;;; par-cxcmd2-5x5-crack.el --- deterministic 5x5-crack sweep
;;; -*- lexical-binding: t; -*-
(when (featurep 'nelisp-emacs)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop.el"
                               (file-name-directory load-file-name))))
(load-file (expand-file-name "../tools/ai/command-sweep-cxcmd2.el" (file-name-directory load-file-name)))
(with-current-buffer (get-buffer-create "*cxcmd2*")
  (cxcmd2-run "5x5-crack"))
(require 'ert)
(ert-deftest par-cxcmd2-5x5-crack-is-interactive ()
  (should (commandp '5x5-crack)))
