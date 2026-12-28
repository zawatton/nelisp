;;; par-cxpkg2-propertized-string.el --- reader retains string properties -*- lexical-binding: t; -*-
(let* ((read-result (read-from-string "#(\"a\" 0 1 (face bold))"))
       (value (car read-result)))
  (prin1 (text-properties-at 0 value))
  (terpri))
