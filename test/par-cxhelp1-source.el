;;; par-cxhelp1-source.el --- Help source attribution row -*- lexical-binding: t; -*-

(when (fboundp 'nelisp--write-stdout-bytes)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-help.el"
                               (file-name-directory load-file-name)))
)

(let ((symbol 'abbrev--check-chars))
  (describe-function symbol)
  (with-current-buffer "*Help*"
    (goto-char (point-min))
    (forward-line 2)
    (princ (format "%s|%s\n"
                   (file-name-nondirectory
                    (find-lisp-object-file-name symbol 'defun))
                   (buffer-substring-no-properties (line-beginning-position)
                                                   (line-end-position))))))
