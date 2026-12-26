;;; par-cxman4-smie-setup-parity.el --- SMIE setup contract -*- lexical-binding: t; -*-
(require 'smie)

(prin1 (with-temp-buffer
         (smie-setup nil nil)
         (list (local-variable-p 'smie-grammar)
               (local-variable-p 'indent-line-function)
               (eq forward-sexp-function #'smie-forward-sexp-command))))
(terpri)
(prin1 (with-temp-buffer
         (smie-setup nil #'ignore :forward-token #'identity)
         (list (eq smie-rules-function #'ignore)
               (eq smie-forward-token-function #'identity))))
(terpri)
(prin1 (condition-case err (smie-setup nil)
         (error (list (car err) (cdr err)))))
(terpri)
