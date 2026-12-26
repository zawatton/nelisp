(t t (wrong-number-of-arguments (make-temp-file 0)))
(t t (wrong-number-of-arguments (make-directory 0)))
(nil file-error (wrong-number-of-arguments (delete-directory 0)))
(nil nil (wrong-number-of-arguments (delete-file 0)))
