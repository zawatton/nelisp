;;; par-cxman4-smie-parent-p-parity.el --- SMIE parent rule predicate -*- lexical-binding: t; -*-
(require 'smie)
(defvar smie--parent nil)

(prin1 (let ((smie--parent '(nil 1 "wanted")))
         (smie-rule-parent-p "wanted")))
(terpri)
(prin1 (let ((smie--parent '(nil 1 "other")))
         (smie-rule-parent-p "wanted")))
(terpri)
(prin1 (let ((smie--parent '(nil 1 17)))
         (smie-rule-parent-p 17)))
(terpri)
