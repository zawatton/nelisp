(defun nelisp--syntax-after-reference (pos)
  (unless (or (< pos (point-min)) (>= pos (point-max)))
    (let ((st (if parse-sexp-lookup-properties
                  (get-text-property pos 'syntax-table))))
      (if (consp st) st (aref (or st (syntax-table)) (char-after pos))))))
(defun syntax-after (&rest args)
  (unless (= (length args) 1)
    (signal 'wrong-number-of-arguments (list '(1 . 1) (length args))))
  (nelisp--syntax-after-reference (car args)))
