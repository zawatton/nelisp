;;; par-error-message-circular.el --- circular error data -*- lexical-binding: t -*-

;;; Code:

(dolist (err (list (let ((e (list 'error))) (setcdr e e) e)
                   (let ((e (list 'error "a" 1))) (setcdr (cddr e) (cdr e)) e)))
  (prin1 (condition-case error
             (error-message-string err)
           (circular-list (car error))))
  (terpri))
(prin1 (prin1-to-string 37.0))
(terpri)

;;; par-error-message-circular.el ends here
