;; -*- lexical-binding: t; -*-
(unless (subr-primitive-p (symbol-function 'call-interactively))
  (add-to-list 'load-path
               (expand-file-name "../packages/emacs-lib-core/src"
                                 (file-name-directory load-file-name)))
  (dolist (var '(pcomplete-command-completion-function
                 pcomplete-command-name-function
                 pcomplete-default-completion-function
                 pcomplete-parse-arguments-function
                 pcomplete-termination-string))
    (when (boundp var) (makunbound var)))
  (load (expand-file-name "../packages/emacs-lib-core/src/emacs-textmodes-stub.el"
                          (file-name-directory load-file-name)) nil t))
(load (expand-file-name "../tools/ai/command-sweep.el"
                        (file-name-directory load-file-name)) nil t)
(setenv "COMMAND_SWEEP_CHILD" "pcomplete-expand")
(setenv "COMMAND_SWEEP_TEXT" "alpha beta\ngamma delta\n")
(command-sweep-main)
