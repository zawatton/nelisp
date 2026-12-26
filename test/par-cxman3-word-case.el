;;; -*- lexical-binding: t; -*-
(with-temp-buffer
  (insert "élan alpha")
  (goto-char (point-min))
  (upcase-word 1)
  (let ((upper (buffer-string)))
    (downcase-word 1)
    (let ((lower (buffer-string)))
      (goto-char (point-min))
      (capitalize-word 1)
      (let ((capital (buffer-string)))
        (prin1 (list upper lower capital
                     (condition-case e (upcase-word "bad") (error (cons 'error e)))
                     (condition-case e (downcase-word -1) (error (cons 'error e)))
                     (condition-case e (capitalize-word nil) (error (cons 'error e)))))
        (terpri)))))
