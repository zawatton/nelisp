;;; -*- lexical-binding: t; -*-
(let ((upper (with-temp-buffer
                (insert "alpha")
                (upcase-region (point-min) (point-max))
                (buffer-string)))
      (lower (with-temp-buffer
               (insert "ALPHA")
               (downcase-region (point-min) (point-max))
               (buffer-string)))
      (capital (with-temp-buffer
                 (insert "alpha beta")
                 (capitalize-region (point-min) (point-max))
                 (buffer-string)))
      (empty-upper (with-temp-buffer (upcase-region 1 1)))
      (empty-lower (with-temp-buffer (downcase-region 1 1)))
      (empty-capital (with-temp-buffer (capitalize-region 1 1))))
  (prin1 (list upper lower capital empty-upper empty-lower empty-capital
               (condition-case e (upcase-region nil 2) (error (cons 'error e)))
               (condition-case e (downcase-region nil 2) (error (cons 'error e)))
               (condition-case e (capitalize-region nil 2) (error (cons 'error e)))))
  (terpri))
