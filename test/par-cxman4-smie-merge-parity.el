;;; par-cxman4-smie-merge-parity.el --- SMIE table merge -*- lexical-binding: t; -*-
(require 'smie)

(prin1 (let ((merged (smie-merge-prec2s
                      (smie-precs->prec2 '((left "+")))
                      (smie-precs->prec2 '((left "*"))))))
         (list (hash-table-p merged) (hash-table-count merged))))
(terpri)
(prin1 (smie-merge-prec2s))
(terpri)
(prin1 (condition-case err (smie-merge-prec2s 17)
         (error (list (car err) (cdr err)))))
(terpri)
