;;; par-cxhelp1-back.el --- Help navigation row -*- lexical-binding: t; -*-

(describe-variable 'fill-column)
(describe-variable 'fill-column)
(with-current-buffer "*Help*"
  (help-go-back)
  (princ (format "%s\nPOINT=%d\n"
                 (buffer-substring-no-properties (point-min) (point-max))
                 (point))))
