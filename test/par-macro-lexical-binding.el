;;; par-macro-lexical-binding.el --- Evaluator macro lexical mode -*- lexical-binding: nil; -*-

(eval '(progn
         (defmacro par-macro-lb () lexical-binding)
         (defun par-macro-lb-f () (par-macro-lb))
         (defalias 'par-macro-lb-g (lambda () (par-macro-lb)))
         (defmacro par-macro-lb-inner () lexical-binding)
         (defmacro par-macro-lb-outer () '(par-macro-lb-inner))
         (defmacro par-macro-lb-exit ()
           (throw 'par-macro-lb-exit lexical-binding)))
       t)

(prin1 (list 'probe (par-macro-lb-f) (par-macro-lb-g)
             (eval '(par-macro-lb) t) (eval '(par-macro-lb) nil)))
(terpri)

(prin1 (let ((dynamic-closure (eval '(lambda () (par-macro-lb)) nil)))
         (let ((lexical-binding t))
           (list 'dynamic-closure (funcall dynamic-closure) lexical-binding))))
(terpri)

(prin1 (let ((lexical-binding nil))
         (list 'nonlocal
               (catch 'par-macro-lb-exit (eval '(par-macro-lb-exit) t))
               lexical-binding)))
(terpri)

(prin1 (list 'nested (eval '(par-macro-lb-outer) t)
             (eval '(par-macro-lb-outer) nil)))
(terpri)

(prin1 (list 'macroexpand
             (let ((lexical-binding t)) (macroexpand '(par-macro-lb)))
             (let ((lexical-binding nil)) (macroexpand '(par-macro-lb)))))
(terpri)
