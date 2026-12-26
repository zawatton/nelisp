;;; -*- lexical-binding: t; -*-
(let* ((outer (eval '(lambda () (let ((a 1)) (lambda () a))) '((keep . 2) t)))
       (inner (funcall outer)))
  (prin1 (condition-case err (aref inner 2) (error (list 'error err))))
  (terpri))
