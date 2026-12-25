;;; par-fx-binding-source.el --- Source one-binding scopes -*- lexical-binding: t; -*-

(defun par-fx-binding-row (name value)
  (prin1 (list name value))
  (terpri))

(defun par-fx-binding-eval-error (form)
  (condition-case err (eval form t)
    (error (car err))))

;; Eval keeps these forms on the source path. The initializer can see the
;; preceding lexical binding, and two escaping closures keep distinct cells.
(par-fx-binding-row
 'lexical
 (eval '(let ((x 6))
          (list (let ((x (+ x 1))) x)
                (let* ((x (+ x 2))) x)
                x))
       t))
(let* ((closures (eval '(list (let ((x (list 9)))
                                (lambda () (setcar x (1+ (car x)))))
                              (let* ((x (list 19)))
                                (lambda () (setcar x (1+ (car x))))))
                       t))
       (a (car closures))
       (b (cadr closures)))
  (garbage-collect)
  (par-fx-binding-row 'escape (list (funcall a) (funcall b) (funcall a))))

(defvar par-fx-binding-calls 0)
(defun par-fx-binding-declare (name)
  (setq par-fx-binding-calls (1+ par-fx-binding-calls))
  (eval (list 'defvar name ''outside) t)
  'inside)

(par-fx-binding-row
 'late-special
 (list (eval '(let ((par-fx-binding-a (par-fx-binding-declare 'par-fx-binding-a)))
                (symbol-value 'par-fx-binding-a)) t)
       (symbol-value 'par-fx-binding-a)
       (catch 'par-fx-binding-exit
         (eval '(let* ((par-fx-binding-b (par-fx-binding-declare 'par-fx-binding-b)))
                  (throw 'par-fx-binding-exit (symbol-value 'par-fx-binding-b)))
               t))
       (symbol-value 'par-fx-binding-b)
       par-fx-binding-calls))

(par-fx-binding-row
 'errors
 (mapcar #'par-fx-binding-eval-error
         '((let ((7 1)) nil)
           (let* ((7 1)) nil)
           (let ((t 1)) nil)
           (let* ((t 1)) nil)
           (let ((x 1 2)) x)
           (let* ((x 1 2)) x)
           (let ((x . 4)) x)
           (let* ((x . 4)) x)
           (let ((x (signal 'arith-error nil))) x)
           (let* ((x (signal 'arith-error nil))) x))))

(let ((symbols-with-pos-enabled nil))
  (let ((variable (position-symbol 'par-fx-binding-positioned 42)))
    (par-fx-binding-row
     'positioned
     (list (par-fx-binding-eval-error (list 'let (list (list variable 17)) variable))
           (par-fx-binding-eval-error (list 'let* (list (list variable 18)) variable))))))

(defun par-fx-binding-initializer () 23)
(let ((saved (symbol-function 'par-fx-binding-initializer)))
  (unwind-protect
      (progn
        (fset 'par-fx-binding-initializer (lambda () 29))
        (par-fx-binding-row
         'rebound
         (list (eval '(let ((x (par-fx-binding-initializer))) x) t)
               (eval '(let* ((x (par-fx-binding-initializer))) x) t))))
    (fset 'par-fx-binding-initializer saved)))
