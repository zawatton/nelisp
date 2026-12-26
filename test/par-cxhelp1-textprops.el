;;; par-cxhelp1-textprops.el --- Text properties help row -*- lexical-binding: t; -*-

(with-temp-buffer
  (insert (propertize "x" 'face 'bold 'help-echo "cxhelp1"))
  (describe-text-properties 1))
(with-current-buffer "*Help*"
  (princ (format "%s\nPOINT=%d\n"
                 (buffer-substring-no-properties (point-min) (point-max)) (point))))
