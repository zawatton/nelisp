;;; -*- lexical-binding: t; -*-
(when (featurep 'nelisp-emacs)
  (load-file
   (expand-file-name "../packages/emacs-lib-core/src/nelisp-emacs-compat.el"
                     (file-name-directory load-file-name))))
(defun par-cxcmd2-search-failure ()
  (with-temp-buffer
    (insert "match")
    (goto-char (point-min))
    (re-search-forward "match")
    (re-search-forward "missing" nil t)
    (match-data)))
(prin1 (par-cxcmd2-search-failure))
(terpri)
(require 'ert)
(ert-deftest par-cxcmd2-failed-search-retains-match-data ()
  (should (par-cxcmd2-search-failure)))
