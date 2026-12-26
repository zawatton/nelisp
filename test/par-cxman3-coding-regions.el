;;; -*- lexical-binding: t; -*-
(with-temp-buffer
  (insert "plain text")
  (let ((found (car (find-coding-systems-region (point-min) (point-max))))
        (checked (check-coding-systems-region (point-min) (point-max) '(utf-8-unix)))
        (detected (detect-coding-region (point-min) (point-max)))
        (empty-found (with-temp-buffer (car (find-coding-systems-region 1 1))))
        (empty-checked (with-temp-buffer (check-coding-systems-region 1 1 '(utf-8-unix))))
        (empty-detected (with-temp-buffer (detect-coding-region 1 1))))
    (prin1 (list found checked detected empty-found empty-checked empty-detected
                 (condition-case e (find-coding-systems-region nil 2) (error (cons 'error e)))
                 (condition-case e (check-coding-systems-region nil 2 '(utf-8-unix)) (error (cons 'error e)))
                 (condition-case e (detect-coding-region nil 2) (error (cons 'error e)))))
    (terpri)))
