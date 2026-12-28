;;; -*- lexical-binding: t; -*-
(with-temp-buffer
  (insert "a\nb\nλ")
  (goto-char (point-min))
  (let ((a (next-line)) (p1 (point)))
    (goto-char (point-max))
    (let ((b (next-line -1)) (p2 (point)))
      (prin1 (list a p1 b p2
                   (condition-case e (next-line "bad")
                     (error (cons 'error e)))
                   (condition-case e (next-line 1 2)
                     (error (cons 'error e)))))
      (terpri))))
