;;; par-nnheader-source.el --- Minimal GNU Gnus dependency closure -*- lexical-binding: t; -*-
;; nnheader belongs on the ordinary load path, not in the preload set.
(prin1 (list 'preloaded (featurep 'nnheader) (featurep 'gnus)
             (fboundp 'nnheader-parse-nov)))
(terpri)
(let ((required (require 'nnheader)))
  (load "nnheader.el" nil t)
  (prin1 (list required (featurep 'range)
             (featurep 'mail-utils) (featurep 'mm-util) (featurep 'gnus-util)
             (fboundp 'nnheader-insert-file-contents)
               (featurep 'gnus) (featurep 'emacs-tier3-facades)))
  (terpri))
