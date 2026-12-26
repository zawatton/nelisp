;;; par-cxhelp1-back.el --- Help navigation row -*- lexical-binding: t; -*-

(load-file (expand-file-name "cxhelp1-help-snapshot.el" (file-name-directory load-file-name)))

(describe-variable 'fill-column)
(describe-variable 'fill-column)
(with-current-buffer "*Help*"
  (help-go-back)
  (cxhelp1-help--print-snapshot "*Help*")
  (princ (format "%s\nPOINT=%d\n"
                 (buffer-substring-no-properties (point-min) (point-max))
                 (point))))
