;;; par-cxhelp1-source-map.el --- GNU source map parity row -*- lexical-binding: t; -*-

(load-file (expand-file-name "cxhelp1-help-snapshot.el" (file-name-directory load-file-name)))

(when (fboundp 'nelisp--write-stdout-bytes)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-help.el"
                               (file-name-directory load-file-name))))

(let ((symbol 'write-file-hooks))
  (describe-variable symbol)
(cxhelp1-help--print-snapshot "*Help*")
  (with-current-buffer "*Help*"
    (goto-char (point-min))
    (forward-line 2)
    (princ (format "%s|%s\n"
                   (file-name-nondirectory
                    (find-lisp-object-file-name symbol 'defvar))
                   (buffer-substring-no-properties (line-beginning-position)
                                                   (line-end-position))))))
