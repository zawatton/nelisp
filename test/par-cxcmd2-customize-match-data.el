;;; -*- lexical-binding: t; -*-
(require 'autoinsert)

(when (featurep 'nelisp-emacs)
  (load-file
   (expand-file-name "../packages/emacs-lib-core/src/emacs-subr-extras.el"
                     (file-name-directory load-file-name))))
(set-match-data nil)
(customize-mark-as-set 'auto-insert-mode)
(prin1 (match-data))
(terpri)
(require 'ert)
(ert-deftest par-cxcmd2-customize-mark-as-set-preserves-match-data ()
  (set-match-data nil)
  (customize-mark-as-set 'auto-insert-mode)
  (should-not (match-data)))
