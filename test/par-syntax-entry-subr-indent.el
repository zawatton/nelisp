;;; par-syntax-entry-subr-indent.el --- Reindent the start of subr.el -*- lexical-binding: t; -*-

(let ((fixture (expand-file-name "../vendor/emacs-lisp/subr.el"
                                 (file-name-directory load-file-name))))
  (with-temp-buffer
    (insert-file-contents fixture)
    (goto-char (point-min))
    (forward-line 3000)
    (delete-region (point) (point-max))
    (goto-char (point-min))
    (while (re-search-forward "^[ \t]+" nil t)
      (replace-match "" t t))
    (emacs-lisp-mode)
    (let ((inhibit-message t))
      (indent-region (point-min) (point-max)))
    (let ((bytes (encode-coding-string (buffer-string) 'utf-8-unix)))
      (prin1 (list 'subr-indent (length bytes) (secure-hash 'sha256 bytes)))
      (terpri))))
