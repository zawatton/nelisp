;;; par-cxman4-smie-grammar-parity.el --- SMIE grammar conversion -*- lexical-binding: t; -*-
(require 'smie)

(prin1 (smie-prec2->grammar (smie-precs->prec2 '((left "+")))))
(terpri)
(prin1 (smie-prec2->grammar (make-hash-table :test 'equal)))
(terpri)
(prin1 (condition-case err (smie-prec2->grammar 17)
         (error (list (car err) (cdr err)))))
(terpri)
