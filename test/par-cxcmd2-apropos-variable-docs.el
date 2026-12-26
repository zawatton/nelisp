;;; -*- lexical-binding: t; -*-
(when (featurep 'nelisp-emacs)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-subr-extras.el"
                               (file-name-directory load-file-name))))
(require 'apropos)
(apropos-variable "display-fill-column-indicator")
(with-current-buffer "*Apropos*"
  (prin1 (buffer-string))
  (terpri))
(require 'ert)
(ert-deftest par-cxcmd2-apropos-variable-cvars-have-documentation ()
  (dolist (symbol '(display-fill-column-indicator
                    display-fill-column-indicator-character
                    display-fill-column-indicator-column
                    global-display-fill-column-indicator-mode
                    global-display-fill-column-indicator-modes))
    (should (get symbol 'variable-documentation))))
