;;; par-cxman4-smie-rules-parity.el --- SMIE token rule predicates -*- lexical-binding: t; -*-
(require 'smie)
(defvar smie--after nil)

(prin1 (with-temp-buffer
         (let ((smie--after nil))
           (smie-setup '(("tok" 1 1)) #'ignore
                       :forward-token (lambda () "tok")
                       :backward-token (lambda () "tok"))
           (list (smie-rule-next-p "tok")
                 (smie-rule-next-p "missing")
                 (smie-rule-next-p)))))
(terpri)
(prin1 (with-temp-buffer
         (let ((smie--after nil))
           (smie-setup '(("tok" 1 1)) #'ignore
                       :forward-token (lambda () "tok")
                       :backward-token (lambda () "tok"))
           (list (smie-rule-prev-p "tok")
                 (smie-rule-prev-p "missing")
                 (smie-rule-prev-p 17)))))
(terpri)
