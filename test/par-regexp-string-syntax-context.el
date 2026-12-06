;;; par-regexp-string-syntax-context.el --- String regexp syntax context -*- lexical-binding: t; -*-

(with-temp-buffer
  (insert "xx é日 #")
  (set-syntax-table (copy-syntax-table))
  (modify-syntax-entry ?# "w")
  (let ((parse-sexp-lookup-properties t)
        (case-fold-search nil)
        (subject "xx é日 #"))
    (dolist (override '(nil "." " "))
      (when override
        (put-text-property (point-min) (point-max) 'syntax-table
                           (string-to-syntax override)))
      (dolist (pattern '("\\w+" "\\s." "\\s-+" "\\b日\\b" "[[:word:]]+" "\\w\\'"))
        (let ((start (string-match pattern subject)))
          (prin1 (list start (and start (match-data t))
                       (string-match-p pattern subject)))
          (terpri))))))
