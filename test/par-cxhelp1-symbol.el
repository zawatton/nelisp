;;; par-cxhelp1-symbol.el --- Symbol help comparison row -*- lexical-binding: t; -*-

(when (fboundp 'nelisp--write-stdout-bytes)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-help.el"
                               (file-name-directory load-file-name))))
(describe-symbol 'fill-column)
(with-current-buffer "*Help*"
  (princ (format "%s\nPOINT=%d\n"
                 (buffer-substring-no-properties (point-min) (point-max)) (point))))
