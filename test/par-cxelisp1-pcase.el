;;; -*- lexical-binding: t; -*-
(require 'pcase)
(require 'macroexp)
(defun cx-normalize (x table)
  (cond
   ((symbolp x)
    (let ((name (symbol-name x)))
      (if (or (intern-soft name) (gethash x table)) x
        (let ((g (intern (format "cx-g%u" (hash-table-count table)))))
          (puthash x g table) g))))
   ((consp x) (cons (cx-normalize (car x) table) (cx-normalize (cdr x) table)))
   ((vectorp x) (mapcar (lambda (e) (cx-normalize e table)) (append x nil)))
   (t x)))
(defconst cx-pcase-forms
  '((pcase x ('a 1) (_ 2))
    (pcase x ((pred symbolp) 'sym) (_ 'other))
    (pcase x ((and (pred integerp) (guard (> x 2))) 'big) (_ 'small))
    (pcase x ((or 'a 'b) 'ab) (_ 'other))
    (pcase-let ((`(,a ,b) x)) (list a b))
    (pcase-let* ((`(,a ,b) x) (c (+ a b))) c)
    (pcase-dolist (`(,a . ,b) x) (list a b))
    (pcase-lambda (`(,a ,b)) (+ a b))
    (pcase x ((app car 'a) 'head-a) (_ 'other))
    (pcase x ((pred null) 'empty) (_ 'nonempty))))
(dolist (form cx-pcase-forms)
  (prin1 (list 'expand form
    (condition-case err (cx-normalize (macroexpand-all form) (make-hash-table :test #'eq))
      (error (list 'error err))))) (terpri))
(defconst cx-pcase-behaviors
  '((pcase x ('a 1) (_ 2))
    (pcase x ((pred numberp) (+ x 10)) (_ nil))
    (pcase x (`(,a . ,b) (list b a)) (_ 'no))
    (pcase x ((and (pred integerp) (guard (> x 2))) 'big) (_ 'small))))
(dolist (form cx-pcase-behaviors)
  (let ((inputs '(a 3 (x . y))))
    (prin1 (list 'behavior form
      (mapcar (lambda (x) (condition-case err (funcall (eval `(lambda (x) ,form) t) x) (error (list 'error err)))) inputs)
      (mapcar (lambda (x) (condition-case err (funcall (byte-compile (eval `(lambda (x) ,form) t)) x) (error (list 'error err)))) inputs)))
    (terpri)))
