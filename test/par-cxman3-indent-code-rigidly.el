;;; -*- lexical-binding: t; -*-
(let ((normal (with-temp-buffer
                 (insert "code\n;; comment")
                 (indent-code-rigidly (point-min) (point-max) 2)
                 (buffer-string)))
      (empty (with-temp-buffer (indent-code-rigidly 1 1 0))))
  (prin1 (list normal empty
               (condition-case e (indent-code-rigidly nil 2 1) (error (cons 'error e)))))
  (terpri))
