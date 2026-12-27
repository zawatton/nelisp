;;; -*- lexical-binding: t; -*-
(with-temp-buffer
  (insert "one\ntwo\nthree")
  (goto-char (point-max))
  (let ((a (previous-line)) (p1 (point)))
    (goto-char (point-min))
    (let ((b (previous-line 0)) (p2 (point)))
      (prin1 (list a p1 b p2
                   (condition-case e (previous-line "bad")
                     (error (cons 'error e)))
                   (condition-case e (previous-line 1 2)
                     (error (cons 'error e)))))
      (terpri))))
