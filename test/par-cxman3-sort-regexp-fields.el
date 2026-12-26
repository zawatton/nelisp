;;; -*- lexical-binding: t; -*-
(let ((normal (with-temp-buffer
                 (insert "zebra\nalpha\nbeta")
                 (sort-regexp-fields nil "^.*$" "." (point-min) (point-max))
                 (buffer-string)))
      (empty (with-temp-buffer (sort-regexp-fields nil "^.*$" "." 1 1))))
  (prin1 (list normal empty
               (condition-case e (sort-regexp-fields nil nil "x" 1 2) (error (cons 'error e)))
               (condition-case e (sort-regexp-fields nil "^.*$" "." nil 2) (error (cons 'error e)))))
  (terpri))
