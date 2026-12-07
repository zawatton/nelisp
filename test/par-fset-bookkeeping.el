;;; par-fset-bookkeeping.el --- Raw definition replacement -*- lexical-binding: t; -*-

(put 'par-fset-target 'defalias-fset-function
     (lambda (&rest _) (error "fset invoked the defalias hook")))
(put 'par-fset-target 'function-documentation "Name documentation.")
(fset 'par-fset-target '(autoload "par-fset-missing" nil nil nil))
(prin1 (list (autoloadp (symbol-function 'par-fset-target))
             (documentation-property 'par-fset-target 'function-documentation)))
(terpri)
(fset 'par-fset-target (byte-compile '(lambda () 42)))
(fset 'par-fset-macro (cons 'macro (lambda (value) (list 'quote value))))
(prin1 (list (autoloadp (symbol-function 'par-fset-target))
             (par-fset-target) (macrop 'par-fset-macro)
             (eval '(par-fset-macro absent) t)))
(terpri)
