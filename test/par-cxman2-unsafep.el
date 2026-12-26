;;; par-cxman2-unsafep.el --- unsafep calls -*- lexical-binding: t; -*-
(require 'unsafep)
(prin1 (list 'unsafep-normal (unsafep '(+ 1 2)))) (terpri)
(prin1 (list 'unsafep-edge (unsafep '(delete-file "x")))) (terpri)
(prin1 (list 'unsafep-wrong (unsafep 17))) (terpri)
