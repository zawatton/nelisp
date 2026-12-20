;;; par-raw-byte-width.el --- columns and widths of raw bytes  -*- lexical-binding: t; -*-
(princ (format "%S\n" (list (char-width #x3fffe9) (char-width #x3fff80) (char-width #x3fffff) (char-width #x3fff7f) (char-width 233)
                            (string-width (string #x3fffe9)) (string-width (string ?a #x3fff80 #x3042)))))
(dolist (mb '(nil t))
  (with-temp-buffer
    (set-buffer-multibyte mb)
    (insert "ab" (if mb (string #x3fffe9) "\351") "\x01" "\x7f" (if mb (string 133) "\205") "\tz")
    (princ (format "%S %S\n" mb (mapcar (lambda (p) (goto-char p) (current-column)) '(1 2 3 4 5 6 7 8 9))))
    (dolist (c '(3 4 5 6 8 10 14 20))
      (goto-char 1) (princ (format "%S\n" (list c (move-to-column c) (point)))))))
