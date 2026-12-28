;;; -*- lexical-binding: t; -*-
(with-temp-buffer
  (insert "abcd")
  (put-text-property 2 4 'demo t)
  (goto-char (point-min))
  (let ((forward (text-property-search-forward 'demo t t)))
    (goto-char (point-max))
    (let ((backward (text-property-search-backward 'demo t t)))
      (prin1 (list forward backward
                   (text-property-search-forward 'absent t t)
                   (condition-case e (text-property-search-forward 1 t t)
                     (error (cons 'error e)))
                   (condition-case e (text-property-search-forward 'demo t t t t)
                     (error (cons 'error e)))))
      (terpri))))
