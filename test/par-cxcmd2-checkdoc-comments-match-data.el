;;; -*- lexical-binding: t; -*-
(when (featurep 'nelisp-emacs)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-subr-extras.el"
                               (file-name-directory load-file-name))))
(require 'checkdoc)
(with-temp-buffer
  (set-match-data nil)
  (condition-case err
      (call-interactively 'checkdoc-comments)
    (error (prin1 (list (error-message-string err) (match-data))) (terpri))))
(require 'ert)
(ert-deftest par-cxcmd2-checkdoc-comments-preserves-match-data-on-error ()
  (with-temp-buffer
    (set-match-data nil)
    (should-error (checkdoc-comments))
    (should-not (match-data))))
(ert-deftest par-cxcmd2-checkdoc-family-preserves-match-data ()
  (with-temp-buffer
    (set-match-data nil)
    (checkdoc)
    (should-not (match-data))
    (set-match-data nil)
    (checkdoc-continue)
    (should-not (match-data))))
