;;; par-cxman4-documentation-lookup.el --- Documentation lookup parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1
 (list
  (list (and (documentation 'forward-char) t)
        (documentation-property 'ignore 'cxman4-no-doc)
        (cxman4-capture-call #'documentation 17))
  (list (and (documentation-property 'forward-char 'function-documentation) t)
        (documentation-property 'ignore 'cxman4-no-doc)
        (cxman4-capture-call #'documentation-property 17 'function-documentation))))
(terpri)
