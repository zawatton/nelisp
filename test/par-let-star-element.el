;;; par-let-star-element.el --- let* elements which are no list -*- lexical-binding: t; -*-
;; An element that is neither a symbol nor a list ended the process.
(dolist (form '((let* (3) 1) (let* ("x") 1) (let* (1.5) 1) (let* ([a 1]) 1)
                (let* ((a 1) 3) a) (let* (nil) 1) (let* ((a 1) b) (list a b))
                (let (3) 1) (let ((a 1) "x") a)))
  (dolist (lexical '(t nil))
    (prin1 (list form lexical (condition-case err (eval form lexical) (error err))))
    (terpri)))
;;; par-let-star-element.el ends here
