;;; -*- lexical-binding: t; -*-
(with-temp-buffer
  (insert "ab")
  (goto-char 2)
  (let ((a (newline 1)) (p1 (point)) (s1 (buffer-string)))
    (goto-char (point-min))
    (let ((b (newline 0)) (s2 (buffer-string)))
      (prin1 (list a p1 s1 b s2
                   (condition-case e (newline -1)
                     (error (cons 'error e)))
                   (condition-case e (newline "bad")
                     (error (cons 'error e)))))
      (terpri))))
