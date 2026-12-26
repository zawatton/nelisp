;;; par-func-arity-nil.el --- func-arity error compatibility -*- lexical-binding: t; -*-
(prin1 (condition-case err (func-arity nil) (error err)))
(terpri)
