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
(with-temp-buffer
  (insert "abc")
  (goto-char (point-min))
  (set-match-data nil)
  (call-interactively 'delete-char)
  (princ (format "MATCH %S\\n" (match-data t))))
