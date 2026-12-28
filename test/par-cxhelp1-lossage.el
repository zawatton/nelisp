;;; par-cxhelp1-lossage.el --- Lossage help parity -*- lexical-binding: t; -*-

(load-file (expand-file-name "cxhelp1-help-snapshot.el" (file-name-directory load-file-name)))

(view-lossage)
(cxhelp1-help--print-snapshot "*Help*")
(with-current-buffer "*Help*"
  (princ (format "%s\nPOINT=%d\n"
                 (buffer-substring-no-properties (point-min) (point-max)) (point))))
