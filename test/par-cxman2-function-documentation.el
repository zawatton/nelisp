;;; par-cxman2-function-documentation.el --- Dynamic closure docs -*- lexical-binding: t; -*-
(defun cxman2-doc-maker (x)
  (lambda (y)
    (:documentation (format "Add %S to the argument Y." x))
    (+ x y)))
(defalias 'cxman2-doc5 (cxman2-doc-maker 5))
(prin1 (list 'doc-normal (documentation 'cxman2-doc5))) (terpri)
(prin1 (list 'doc-call (cxman2-doc5 3))) (terpri)
(condition-case err
    (documentation 17)
  (error (prin1 (list 'wrong-type (car err) (cdr err))) (terpri)))
