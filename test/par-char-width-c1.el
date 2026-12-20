;;; par-char-width-c1.el --- width of C1 control characters  -*- lexical-binding: t; -*-
(dolist (c '(#x7f #x80 #x85 #x9f #xa0 #xad #x300 #x2014 #xff71 #x4e00 9 10 0 1 #x1f))
  (princ (format "%x %S %S %S\n" c (char-width c) (string-width (string c)) (string-width (concat "a" (string c) "b")))))
(princ (format "%S\n" (string-width (apply #'string (number-sequence #x7f #xa0)))))
(princ (format "%S\n" (truncate-string-to-width (concat "ab" (string #x80) "cd") 5)))
(princ (format "%S\n" (truncate-string-to-width (concat "ab" (string #x9f) "cd") 6 nil ?.)))
(with-temp-buffer
  (insert "ab" (string #x80) "c")
  (princ (format "%S %S\n" (current-column) (progn (move-to-column 6) (point)))))
;;; par-char-width-c1.el ends here
