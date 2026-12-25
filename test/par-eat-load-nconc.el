;;; par-eat-load-nconc.el --- Destructive list splicing parity -*- lexical-binding: t; -*-

(let* ((first (list 'a 'b))
       (last (list 'c))
       (link (cdr first))
       (arguments (list first nil last 'dotted))
       (result (apply #'nconc arguments)))
  (prin1 (list 'splice result (eq result first) (eq (cdr result) link)
               (eq (cddr result) last) (null (cadr arguments))))
  (terpri))

(dolist (lists '(() (nil) (nil nil) (tail) (nil tail)))
  (prin1 (list 'empty-or-final-atom lists (apply #'nconc lists)))
  (terpri))

(let* ((list (cons 'a 'old-tail))
       (result (nconc list nil)))
  (prin1 (list 'detach-dotted-tail (eq result list) list))
  (terpri))

(let* ((list (list 'a))
       (condition (condition-case e (nconc list nil 'invalid nil) (error e))))
  (prin1 (list 'invalid-nonfinal condition list))
  (terpri))

(let* ((tail (list 'b 'c))
       (list (cons 'a tail)))
  (setcdr (cdr tail) tail)
  (let ((condition (condition-case e (nconc list nil) (error e))))
    (prin1 (list 'cycle (car condition) (car (cadr condition))
                 (eq (nconc nil list) list) (eq (cdddr list) tail)))
    (terpri)))
