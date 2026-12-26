;;; par-cxman4-smie-hanging-parity.el --- SMIE hanging token predicate -*- lexical-binding: t; -*-
(require 'smie)

(prin1 (with-temp-buffer
         (insert "x +")
         (goto-char (point-max))
         (let ((smie-forward-token-function (lambda () "")))
           (smie-rule-hanging-p))))
(terpri)
(prin1 (with-temp-buffer
         (goto-char (point-min))
         (smie-rule-hanging-p)))
(terpri)
(prin1 (condition-case err (smie-rule-hanging-p 17)
         (error (list (car err) (cdr err)))))
(terpri)
