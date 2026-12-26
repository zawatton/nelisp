;;; par-cxhelp1-mode.el --- Mode help comparison row -*- lexical-binding: t; -*-

(when (fboundp 'nelisp--write-stdout-bytes)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-help.el"
                               (file-name-directory load-file-name))))
(with-temp-buffer
  (fundamental-mode)
  (describe-mode)
  (with-current-buffer "*Help*"
    (princ (format "%s\nPOINT=%d\nLOCAL=%S\n"
                   (buffer-substring-no-properties (point-min) (point-max))
                   (point)
                   (keymapp (current-local-map))))))
