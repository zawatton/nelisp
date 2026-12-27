;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-buffer-p)
  (fmakunbound 'called-interactively-p)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-subr-extras.el"
                               (file-name-directory load-file-name)))
  (fmakunbound 'funcall-interactively)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop.el"
                               (file-name-directory load-file-name)))
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop-builtins.el"
                               (file-name-directory load-file-name))))
(defun cxcmd1-call-interactively-command-match ()
  (interactive)
  (set-match-data '(1 2)))
(with-temp-buffer
  (insert "ab")
  (set-match-data nil)
  (call-interactively #'cxcmd1-call-interactively-command-match)
  (princ (format "MATCH %S\n" (match-data t))))
