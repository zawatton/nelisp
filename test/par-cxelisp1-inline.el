;;; par-cxelisp1-inline.el --- define-inline parity probes -*- lexical-binding: t; -*-
(require 'inline)

(define-inline cxelisp-inline-add (x y)
  (inline-letevals (x y) (inline-quote (+ ,x ,y))))

(prin1 (list 'call (cxelisp-inline-add 2 3)))
(terpri)
(let ((n 0))
  (prin1 (list 'once (cxelisp-inline-add (setq n (1+ n)) (setq n (+ n 10))) n))
  (terpri))
(prin1 (list 'expanded (macroexpand-all '(cxelisp-inline-add 2 3))))
(terpri)
(let ((f (byte-compile '(lambda (x) (cxelisp-inline-add x 1)))))
  (prin1 (list 'bytecode (funcall f 5))))
(terpri)
