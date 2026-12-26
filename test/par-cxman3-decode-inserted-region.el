;;; -*- lexical-binding: t; -*-
(let ((normal (with-temp-buffer
                 (insert "plain text")
                 (decode-coding-inserted-region (point-min) (point-max) "unused.txt")
                 (buffer-string)))
      (empty (with-temp-buffer
               (decode-coding-inserted-region 1 1 "unused.txt")
               (buffer-string))))
  (prin1 (list normal empty
               (condition-case e
                   (with-temp-buffer
                     (insert "x")
                     (decode-coding-inserted-region (point-min) (point-max) nil))
                 (error (cons 'error e)))))
  (terpri))
