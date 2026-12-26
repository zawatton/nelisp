(defun nelisp--checked-insert-buffer-no-properties-arity (native &rest args)
  (condition-case nil
      (apply native args)
    (wrong-number-of-arguments
     (signal 'wrong-number-of-arguments
             (list (func-arity native) (length args))))))
(fset 'insert-buffer-substring-no-properties
      (apply-partially #'nelisp--checked-insert-buffer-no-properties-arity
                       (symbol-function 'insert-buffer-substring-no-properties)))
