;;; par-cxhelp1-textprops.el --- Text properties help row -*- lexical-binding: t; -*-

(load-file (expand-file-name "cxhelp1-help-snapshot.el" (file-name-directory load-file-name)))

(with-temp-buffer
  (insert (propertize "x" 'face 'bold 'help-echo "cxhelp1"))
  (describe-text-properties 1)
  (cxhelp1-help--print-snapshot "*Help*"))
(with-current-buffer "*Help*"
  (princ (format "%s\nPOINT=%d\n"
                 (buffer-substring-no-properties (point-min) (point-max)) (point))))
