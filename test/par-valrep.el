;;; par-valrep.el --- Observable value representations -*- lexical-binding: t; -*-

(defvar par-valrep-dynamic :outside)
(defvar-local par-valrep-local :default)

(defun par-valrep-dispatch (value) value)

(let* ((max most-positive-fixnum)
       (min most-negative-fixnum)
       (wide (1+ max))
       (left (make-symbol "same"))
       (right (make-symbol "same"))
       (cell (cons (list 1) (list 2)))
       (first (car cell))
       (second (cdr cell)))
  (prin1
   (list (mapcar #'type-of (list nil t 0 -1 ?λ wide 1.5 left cell "s" [0]))
         (list (eq nil 0) (eq ?λ 955) (eql 0 0.0)
               (eq left right) (eq first (car cell)) (eq second (cdr cell)))
         (list (= max (1- wide)) (= min (1+ (1- min)))
               (= (- min) wide) (= (read (prin1-to-string wide)) wide))
         (condition-case err (car 0) (wrong-type-argument err))
         (catch 'par-valrep (throw 'par-valrep (list nil 0 left)))))
  (terpri))

(let ((par-valrep-dynamic 0)
      (fallback (symbol-function 'par-valrep-dispatch))
      (advice (lambda (original value) (list :advised (funcall original value)))))
  (unwind-protect
      (with-temp-buffer
        (setq-local par-valrep-local nil)
        (prin1 (list (par-valrep-dispatch nil) par-valrep-dynamic par-valrep-local
                     (default-value 'par-valrep-local)))
        (terpri)
        (fset 'par-valrep-dispatch (lambda (value) (list :new value)))
        (advice-add 'par-valrep-dispatch :around advice)
        (prin1 (par-valrep-dispatch 0))
        (terpri))
    (advice-remove 'par-valrep-dispatch advice)
    (fset 'par-valrep-dispatch fallback)))
