;; -*- lexical-binding: t; -*-
(unless (subr-primitive-p (symbol-function 'call-interactively))
  (add-to-list 'load-path
               (expand-file-name "../packages/emacs-lib-core/src"
                                 (file-name-directory load-file-name)))
  (load (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop.el" (file-name-directory load-file-name)) nil t)
  (load (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop-builtins.el" (file-name-directory load-file-name)) nil t))
(load (expand-file-name "../tools/ai/command-sweep.el"
                        (file-name-directory load-file-name)) nil t)
(defun cxcmd1-capture-event (event)
  (interactive "e")
  (princ (format "EVENT=%S\n" event)))
(setq command-sweep-input '((xterm-paste "alpha")))
(command-sweep--call-interactively 'cxcmd1-capture-event)
