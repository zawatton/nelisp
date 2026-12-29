(dolist (coding '(utf-8 utf-8-unix))
  (setq last-coding-system-used nil)
  (decode-coding-string "" coding)
  (princ (format "%S %S\n" coding last-coding-system-used)))
