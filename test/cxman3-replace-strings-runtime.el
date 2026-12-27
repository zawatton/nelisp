(defun emacs-search-builtins--checked-function-arity (native &rest args)
  (condition-case nil
      (apply native args)
    (wrong-number-of-arguments
     (signal 'wrong-number-of-arguments (list (func-arity native) (length args))))))
(fset 'replace-regexp-in-string
      (apply-partially #'emacs-search-builtins--checked-function-arity
                       (symbol-function 'replace-regexp-in-string)))
