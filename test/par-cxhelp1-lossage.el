;;; par-cxhelp1-lossage.el --- Lossage help parity -*- lexical-binding: t; -*-

(view-lossage)
(with-current-buffer "*Help*"
  (princ (format "%s\nPOINT=%d\n"
                 (buffer-substring-no-properties (point-min) (point-max)) (point))))
