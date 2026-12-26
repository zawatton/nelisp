;;; -*- lexical-binding: t; -*-
(dolist (function '(insert-and-inherit forward-char "λ" "" message
                    car nil ignore (lambda () (interactive))
                    (lambda () t) "x"))
  (condition-case error-data
      (prin1 (list function (commandp function)))
    (error (prin1 (list function 'error error-data))))
  (terpri))
