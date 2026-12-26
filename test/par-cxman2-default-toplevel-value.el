;;; par-cxman2-default-toplevel-value.el --- Top-level value parity -*- lexical-binding: t; -*-
(defvar cxman2-top-level-value 'global-cell)
(defvar cxman2-alias-target 'alias-global-cell)
(defvaralias 'cxman2-top-level-alias 'cxman2-alias-target)
(prin1 (list 'normal (default-toplevel-value 'cxman2-top-level-value))) (terpri)
(prin1 (list 'let-edge
             (let ((cxman2-top-level-value 'let-cell))
               (list (fboundp 'nelisp--env-globals-get-value)
                     (default-value 'cxman2-top-level-value)
                     (default-toplevel-value 'cxman2-top-level-value))))) (terpri)
(prin1 (list 'alias-edge
             (let ((cxman2-alias-target 'alias-let-cell))
               (default-toplevel-value 'cxman2-top-level-alias)))) (terpri)
(condition-case err
    (default-toplevel-value 17)
  (error (prin1 (list 'wrong-type (car err) (cdr err))) (terpri)))
