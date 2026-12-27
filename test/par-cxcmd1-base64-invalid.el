;; -*- lexical-binding: t; -*-
(when (fboundp (quote nelisp-ec-buffer-p))
  (fmakunbound (quote base64-decode-region))
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-cc-fns-1.el" (file-name-directory load-file-name)))
  (fmakunbound (quote called-interactively-p))
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-subr-extras.el" (file-name-directory load-file-name)))
  (fmakunbound (quote funcall-interactively))
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop.el" (file-name-directory load-file-name)))
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop-builtins.el" (file-name-directory load-file-name))))
(with-temp-buffer
  (insert "!")
  (goto-char (point-min))
  (set-mark (point-max))
  (setq mark-active t)
  (set-match-data nil)
  (let ((err nil))
    (condition-case e
        (call-interactively 'base64-decode-region)
      (error (setq err (error-message-string e))))
    (princ (format "text=%S point=%S mark=%S error=%S
"
                   (buffer-string) (point) (mark t) err))))
