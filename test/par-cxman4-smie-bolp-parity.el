;;; par-cxman4-smie-bolp-parity.el --- SMIE beginning of line predicate -*- lexical-binding: t; -*-
(require 'smie)

(prin1 (with-temp-buffer
         (insert "word\n  next")
         (goto-char (point-min))
         (smie-rule-bolp)))
(terpri)
(prin1 (with-temp-buffer
         (insert "   ")
         (goto-char (point-max))
         (smie-rule-bolp)))
(terpri)
(prin1 (condition-case err (smie-rule-bolp 17)
         (error (list (car err) (cdr err)))))
(terpri)
