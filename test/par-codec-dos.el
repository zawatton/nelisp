(let ((encoded (encode-coding-string "a\nb" 'utf-8-dos)))
  (princ (format "%S %S\n" encoded last-coding-system-used)))
(princ (format "%S %S\n"
               (decode-coding-string "a\r\nb" 'utf-8-dos)
               last-coding-system-used))
