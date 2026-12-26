;;; par-func-arity-autoload.el --- func-arity compatibility -*- lexical-binding: t; -*-
(autoload 'par-fa-missing "par-fa-never-file")
(prin1 (condition-case err (func-arity (symbol-function 'par-fa-missing)) (error err)))
(terpri)
