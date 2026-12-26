;;; par-cxman4-completion-tables.el --- Dynamic completion table parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1
 (let ((dynamic (completion-table-dynamic
                 (lambda (prefix)
                   (if (string-prefix-p prefix "alpha") '("alpha" "alpine") nil))))
       (metadata-table (completion-table-with-metadata
                        '("alpha" "alpine" "beta") '((category . cxman4)))))
   (list (list (all-completions "a" dynamic)
               (all-completions "z" dynamic)
               (cxman4-capture-call #'all-completions 17 dynamic))
         (list (all-completions "al" metadata-table)
               (all-completions "z" metadata-table)
               (cxman4-capture-call #'all-completions 17 metadata-table)))))
(terpri)
