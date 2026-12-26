;;; -*- lexical-binding: t; -*-
(when (featurep 'nelisp-emacs)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-subr-extras.el"
                               (file-name-directory load-file-name))))
(require 'apropos)
(apropos-function "sort-lines")
(with-current-buffer "*Apropos*"
  (prin1 (buffer-string))
  (terpri))
(require 'ert)
(ert-deftest par-cxcmd2-apropos-hides-runtime-sort-helper ()
  (apropos-function "sort-lines")
  (with-current-buffer "*Apropos*"
    (should (string-match-p "sort-lines" (buffer-string)))
    (should-not (string-match-p "emacs-edit-sort-lines-direct" (buffer-string)))))
