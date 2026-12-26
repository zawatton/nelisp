(defun emacs-search-builtins--checked-arity (name native &rest args)
  (condition-case nil
      (apply native args)
    (wrong-number-of-arguments
     (signal 'wrong-number-of-arguments (list name (length args))))))
(fset 'replace-match
      (apply-partially #'emacs-search-builtins--checked-arity
                       'replace-match (symbol-function 'replace-match)))
