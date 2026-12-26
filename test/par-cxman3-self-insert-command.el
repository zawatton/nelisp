;;; -*- lexical-binding: t; -*-
(let ((normal (with-temp-buffer
                 (let ((last-command-event ?x))
                   (self-insert-command 1))
                 (buffer-string)))
      (zero (with-temp-buffer
              (let ((last-command-event ?y))
                (self-insert-command 0))
              (buffer-string))))
  (prin1 (list normal zero
               (condition-case e (with-temp-buffer
                                   (let ((last-command-event ?z))
                                     (self-insert-command "bad")))
                 (error (cons 'error e)))))
  (terpri))
