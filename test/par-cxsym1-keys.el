;;; par-cxsym1-keys.el --- C/loadup property-key set comparison -*- lexical-binding: t; -*-
(dolist (name '(default-directory))
  (let ((plist (symbol-plist name)) keys)
    (while plist
      (when (memq (car plist)
                  '(permanent-local safe-local-variable variable-documentation))
        (push (symbol-name (car plist)) keys))
      (setq plist (cddr plist)))
    (prin1 (cons name (sort keys (function string<))))
    (terpri)))
