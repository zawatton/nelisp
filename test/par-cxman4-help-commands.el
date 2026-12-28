;;; par-cxman4-help-commands.el --- Help command substitution -*- lexical-binding: t; -*-

(prin1 (substitute-command-keys "Next: \[forward-char]"))
(terpri)
(prin1 (list (substitute-command-keys "plain text")
             (substitute-command-keys "\<global-map>\[forward-char]")))
(terpri)
