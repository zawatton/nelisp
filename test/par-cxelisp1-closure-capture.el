;;; par-cxelisp1-closure-capture.el --- lexical closure capture probes -*- lexical-binding: t; -*-
(prin1 (list 'read (let ((x 7)) (funcall (lambda () x)))))
(terpri)
(prin1 (list 'read-after-change
             (let ((x 1))
               (let ((f (lambda () x)))
                 (setq x 2)
                 (funcall f)))))
(terpri)
(prin1 (list 'write-capture
             (let ((x 0))
               (let ((f (lambda () (setq x (1+ x)))))
                 (list (funcall f) (funcall f) x)))))
(terpri)
(prin1 (list 'nested
             (let ((x 9))
               (funcall (lambda () (lambda () x))))))
(terpri)
(prin1 (list 'empty-env (funcall (lambda () 3))))
(terpri)
(prin1 (list 'multivar
             (let ((x 2) (y 5))
               (funcall (lambda () (+ x y))))))
(terpri)
