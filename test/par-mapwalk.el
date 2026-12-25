;;; par-mapwalk.el --- mapping when the callback changes things  -*- lexical-binding: t; -*-

(defun par-mw-report (name thunk)
  (prin1 (list name (condition-case err (funcall thunk) (error err))))
  (terpri))

(defvar par-mw-list (number-sequence 1 200))

(par-mw-report 'plain (lambda () (apply #'+ (mapcar (lambda (x) (1+ x)) par-mw-list))))
(par-mw-report 'signal (lambda () (mapc (lambda (x) (when (= x 150) (error "stop %d" x))) par-mw-list)))
(par-mw-report 'throw (lambda () (catch 'out (mapc (lambda (x) (when (= x 7) (throw 'out x))) par-mw-list) nil)))
(par-mw-report 'mutate
               (lambda ()
                 (let ((v (make-vector 4 0)))
                   (mapc (lambda (x) (aset v (% x 4) (+ x (aref v (% x 4))))) par-mw-list)
                   v)))
(par-mw-report 'shorten
               (lambda ()
                 (let ((l (number-sequence 1 10)) (seen nil))
                   (mapc (lambda (x) (push x seen) (when (= x 3) (setcdr (cddr l) nil))) l)
                   (nreverse seen))))
(par-mw-report 'gc (lambda () (length (mapcar (lambda (x) (when (= 0 (% x 50)) (garbage-collect)) (list x)) par-mw-list))))
(par-mw-report 'nested
               (lambda ()
                 (apply #'+ (mapcar (lambda (x) (apply #'+ (mapcar (lambda (y) (* x y)) '(1 2 3))))
                                    par-mw-list))))
(par-mw-report 'redefine
               (lambda ()
                 (fset 'par-mw-fn (lambda (x) (when (= x 5) (fset 'par-mw-fn (lambda (y) (- y)))) x))
                 (mapcar 'par-mw-fn (number-sequence 1 8))))
(par-mw-report 'self-rewrite
               (lambda ()
                 (let* ((f (eval '(lambda (x) (+ x 1)) t))
                        (i 0))
                   (list (mapcar f '(1 2 3))
                         (mapcar (lambda (x) (setq i (+ i 1)) (funcall f x)) '(1 2 3))
                         i))))
(par-mw-report 'arity (lambda () (condition-case e (mapcar (lambda () 1) '(1 2)) (error (car e)))))
(par-mw-report 'optional (lambda () (mapcar (lambda (a &optional b) (list a b)) '(1 2 3))))
(par-mw-report 'rest (lambda () (mapcar (lambda (&rest r) r) '(1 2 3))))
(par-mw-report 'debug (lambda () (let ((debug-on-error t) (debug-on-next-call nil)) (mapcar (lambda (x) (* 2 x)) '(1 2 3)))))
