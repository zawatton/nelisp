;;; -*- lexical-binding: t; -*-
(require 'cl-lib)
(when (featurep 'nelisp-emacs)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-subr-extras.el"
                               (file-name-directory load-file-name))))
(require 'apropos)
(defun par-cxcmd2-apropos-library-call ()
  (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "node")))
    (set-match-data nil)
    (condition-case err
        (call-interactively 'apropos-library)
      (error (prin1 (list (error-message-string err) (match-data))) (terpri)))))
(par-cxcmd2-apropos-library-call)
(require 'ert)
(ert-deftest par-cxcmd2-apropos-library-preserves-match-data-on-error ()
  (par-cxcmd2-apropos-library-call)
  (should-not (match-data)))
