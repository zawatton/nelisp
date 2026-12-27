;; -*- lexical-binding: t; -*-
(when (fboundp (quote nelisp-ec-buffer-p))
  (fmakunbound (quote called-interactively-p))
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-subr-extras.el" (file-name-directory load-file-name)))
  (fmakunbound (quote funcall-interactively))
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop.el" (file-name-directory load-file-name)))
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop-builtins.el" (file-name-directory load-file-name)))
  (fmakunbound (quote delete-char))
  (defvar emacs-buffer-builtins--edit-gate nil)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-buffer-builtins.el" (file-name-directory load-file-name)))
)
(with-temp-buffer
  (insert "alpha beta")
  (goto-char 6)
  (set-match-data nil)
  (let ((current-prefix-arg nil) (prefix-arg nil))
    (call-interactively 'delete-char))
  (princ (format "delete-char|%S|%S|%S
"
                 (buffer-string) (point) (match-data t))))
(with-temp-buffer
  (insert "alpha beta")
  (goto-char 7)
  (set-match-data nil)
  (let ((current-prefix-arg nil) (prefix-arg nil))
    (call-interactively 'delete-backward-char))
  (princ (format "delete-backward-char|%S|%S|%S
"
                 (buffer-string) (point) (match-data t))))
