;;; par-cxhelp1-face.el --- Face help parity row -*- lexical-binding: t; -*-

(load-file (expand-file-name "cxhelp1-help-snapshot.el" (file-name-directory load-file-name)))

(when (fboundp 'nelisp--write-stdout-bytes)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-help.el"
                               (file-name-directory load-file-name))))

(describe-face 'default)
(cxhelp1-help--print-snapshot "*Help*")
(with-current-buffer "*Help*"
  (princ (format "%s\nPOINT=%d\n"
                 (buffer-substring-no-properties (point-min) (point-max)) (point))))
