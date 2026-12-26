;;; par-cxhelp1-char.el --- Character/property help parity -*- lexical-binding: t; -*-

(when (fboundp 'nelisp--write-stdout-bytes)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-help.el"
                               (file-name-directory load-file-name))))
(with-temp-buffer
  (insert (propertize "x" 'face 'bold 'help-echo "cxhelp1"))
  (setq buffer-file-coding-system 'utf-8-unix)
  (goto-char 1)
  (describe-char 1)
  (with-current-buffer "*Help*"
    (princ (format "CHAR\n%s\nPOINT=%d\n"
                   (buffer-substring-no-properties (point-min) (point-max)) (point)))))
