;;; -*- lexical-binding: t; -*-
(let ((fields (with-temp-buffer
                 (insert "z 3\na 2\nb 1")
                 (sort-fields 1 (point-min) (point-max))
                 (buffer-string)))
      (numeric (with-temp-buffer
                 (insert "x 10\nx 2")
                 (sort-numeric-fields 2 (point-min) (point-max))
                 (buffer-string)))
      (columns (with-temp-buffer
                 (insert "z 3\na 2\nb 1")
                 (sort-columns nil (point-min) (point-max))
                 (buffer-string))))
  (with-temp-buffer
    (prin1 (list fields numeric columns
                 (with-temp-buffer (sort-fields 1 1 1))
                 (with-temp-buffer (sort-numeric-fields 1 1 1))
                 (with-temp-buffer (sort-columns nil 1 1))
                 (condition-case e (sort-fields nil 1 2) (error (cons 'error e)))
                 (condition-case e (sort-numeric-fields nil 1 2) (error (cons 'error e)))
                 (condition-case e (sort-columns nil nil 2) (error (cons 'error e)))))
    (terpri)))
