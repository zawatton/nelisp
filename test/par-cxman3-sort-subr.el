;;; -*- lexical-binding: t; -*-
(let ((normal (with-temp-buffer
                 (insert "zebra\nalpha\nbeta\n")
                 (sort-subr nil 'forward-line 'end-of-line)
                 (buffer-string)))
      (empty (with-temp-buffer
               (sort-subr nil 'forward-line 'end-of-line)
               (buffer-string))))
  (prin1 (list normal empty
               (condition-case e (sort-subr nil nil nil) (error (cons 'error e)))))
  (terpri))
