(setq last-coding-system-used nil)
(decode-coding-string "" 'utf-8)
(princ (format "%S\n" last-coding-system-used))
