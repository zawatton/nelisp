;;; par-cxcmd2-bubbles.el --- deterministic bubbles sweep
;;; -*- lexical-binding: t; -*-
(when (featurep 'nelisp-emacs)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop.el"
                               (file-name-directory load-file-name))))
(load-file (expand-file-name "../tools/ai/command-sweep-cxcmd2.el" (file-name-directory load-file-name)))
(with-current-buffer (get-buffer-create "*cxcmd2*")
  (cxcmd2-run "bubbles"))
(require 'ert)
(ert-deftest par-cxcmd2-bubbles-is-interactive ()
  (should (commandp 'bubbles)))
