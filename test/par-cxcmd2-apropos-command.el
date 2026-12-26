;;; par-cxcmd2-apropos-command.el --- common command search query
;;; -*- lexical-binding: t; -*-
(when (featurep 'nelisp-emacs)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop.el"
                               (file-name-directory load-file-name))))
(load-file (expand-file-name "../tools/ai/command-sweep-cxcmd2.el" (file-name-directory load-file-name)))
(with-current-buffer (get-buffer-create "*cxcmd2*")
  (cxcmd2-run "apropos-command"))
(require 'ert)
(ert-deftest par-cxcmd2-apropos-command-is-interactive ()
  (should (commandp 'apropos-command)))
