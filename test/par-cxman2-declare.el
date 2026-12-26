;;; par-cxman2-declare.el --- declare calls -*- lexical-binding: t; -*-
(prin1 (list 'declare-normal (declare (indent 2) (debug t)))) (terpri)
(prin1 (list 'declare-edge (declare))) (terpri)
(prin1 (list 'declare-wrong (declare 17 nil "ignored"))) (terpri)
