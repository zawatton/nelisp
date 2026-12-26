;;; par-cxman4-smie-bnf-parity.el --- SMIE BNF conversion -*- lexical-binding: t; -*-
(require 'smie)

(prin1 (hash-table-count (smie-bnf->prec2 '((expr ("n"))))) )
(terpri)
(prin1 (hash-table-count (smie-bnf->prec2 nil)))
(terpri)
(prin1 (condition-case err (smie-bnf->prec2)
         (error (list (car err) (cdr err)))))
(terpri)
