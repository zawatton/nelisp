;;; -*- lexical-binding: t; -*-
(let ((normal (with-temp-buffer
                (insert "plain text")
                (find-auto-coding "sample.txt" 10)))
      (empty (with-temp-buffer
               (find-auto-coding "sample.txt" 0))))
  (prin1 (list normal empty
               (condition-case e
                   (find-auto-coding "sample.txt")
                 (error (cons 'error e)))))
  (terpri))
