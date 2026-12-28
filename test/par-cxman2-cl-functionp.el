;;; par-cxman2-cl-functionp.el --- cl-functionp calls -*- lexical-binding: t; -*-
(require 'cl-lib)
(prin1 (list 'cl-functionp-normal (cl-functionp (symbol-function 'car)))) (terpri)
(prin1 (list 'cl-functionp-edge (cl-functionp (lambda (x) x)))) (terpri)
(prin1 (list 'cl-functionp-wrong (cl-functionp 17))) (terpri)
(prin1 (list 'cl-functionp-symbol (cl-functionp 'car))) (terpri)
(prin1 (list 'cl-functionp-bytecode (cl-functionp (byte-compile '(lambda (x) x))))) (terpri)
(prin1 (list 'cl-functionp-special (cl-functionp 'if))) (terpri)
