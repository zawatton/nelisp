;;; par-cxman4-smie-precs-parity.el --- SMIE precedence conversion -*- lexical-binding: t; -*-
(require 'smie)

(prin1 (let ((table (smie-precs->prec2 '((left "+" "-") (left "*" "/")))))
         (list (gethash (cons "+" "+") table)
               (gethash (cons "+" "*") table)
               (gethash (cons "*" "+") table))))
(terpri)
(prin1 (hash-table-count (smie-precs->prec2 nil)))
(terpri)
(prin1 (condition-case err (smie-precs->prec2 nil nil)
         (error (list (car err) (cdr err)))))
(terpri)
