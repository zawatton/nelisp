;;; par-command-lazy-vendor.el --- Keep GNU autoloaded packages lazy -*- lexical-binding: t; -*-

(prin1 (list 'lazy-vendor-command-surface
             (featurep 'cdl) (commandp 'cdl-get-file)
             (featurep 'eshell) (commandp 'eshell-command-mode)
             (featurep 'ielm) (commandp 'ielm-change-working-buffer)
             (featurep 'calc) (commandp 'calc-mode)
             (featurep 'tab-line) (commandp 'tab-line-mode)
             (featurep 'vc-git) (commandp 'vc-git-stash-snapshot)))
(terpri)
