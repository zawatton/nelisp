;;; -*- lexical-binding: t; -*-
(when (featurep 'nelisp-emacs)
  (load-file
   (expand-file-name "../packages/emacs-lib-core/src/emacs-cc-coding-3.el"
                     (file-name-directory load-file-name))))
(prin1 (list (coding-system-p 'raw-text) (decode-coding-string "raw" 'raw-text)))
(terpri)
(require 'ert)
(ert-deftest par-cxcmd2-raw-text-decode ()
  (should (equal (decode-coding-string "raw" 'raw-text) "raw")))
