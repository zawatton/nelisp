;; -*- lexical-binding: t; -*-
(defun cxman3-syntax-metadata-capture (thunk)
  (condition-case err (funcall thunk)
    (error (list 'error (car err) (cdr err)))))
(with-temp-buffer
  (insert "x (y)")
  (let ((table (category-table))
        (flush-start (syntax-ppss-flush-cache 1))
        (flush-end (syntax-ppss-flush-cache (point-max))))
    (prin1 (list (char-table-p table)
                 (eq table (category-table))
                 flush-start flush-end
                 (cxman3-syntax-metadata-capture (lambda () (category-table 1)))
                 (cxman3-syntax-metadata-capture (lambda () (syntax-ppss-flush-cache)))))
    (terpri)))
