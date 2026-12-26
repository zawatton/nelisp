;;; -*- lexical-binding: t; -*-
(let ((normal (with-temp-buffer
                (insert "plain text")
                (set-auto-coding "sample.txt" 10)))
      (empty (with-temp-buffer
               (set-auto-coding "sample.txt" 0))))
  (prin1 (list normal empty
               (condition-case e
                   (set-auto-coding "sample.txt")
                 (error (cons 'error e)))))
  (terpri))
