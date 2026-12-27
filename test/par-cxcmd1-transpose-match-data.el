;; -*- lexical-binding: t; -*-
(when (fboundp (quote nelisp-ec-buffer-p))
  (fmakunbound (quote called-interactively-p))
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-subr-extras.el" (file-name-directory load-file-name)))
  (fmakunbound (quote funcall-interactively))
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop.el" (file-name-directory load-file-name)))
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop-builtins.el" (file-name-directory load-file-name)))
  (defvar emacs-buffer-builtins--edit-gate nil)
  (fmakunbound (quote transpose-subr))
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-edit-builtins.el" (file-name-directory load-file-name))))
(with-temp-buffer
  (insert "alpha beta")
  (goto-char 1)
  (set-match-data nil)
  (let ((current-prefix-arg nil) (prefix-arg nil))
    (call-interactively 'transpose-words))
  (princ (format "transpose-words|%S|%S|%S
"
                 (buffer-string) (point) (match-data t))))
