;;; -*- lexical-binding: t; -*-
(let* ((rigid (with-temp-buffer
                (insert "a\nb")
                (indent-rigidly (point-min) (point-max) 2)
                (buffer-string)))
       (region (with-temp-buffer
                 (insert "a\nb")
                 (setq-local indent-line-function (lambda () (indent-to 2)))
                 (indent-region (point-min) (point-max))
                 (buffer-string))))
  (with-temp-buffer
    (prin1 (list rigid region
                 (indent-rigidly 1 1 0)
                 (indent-region 1 1)
                 (condition-case e (indent-rigidly nil 2 1) (error (cons 'error e)))
                 (condition-case e (indent-region nil 2) (error (cons 'error e)))))
    (terpri)))
