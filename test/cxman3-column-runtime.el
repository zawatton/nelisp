(defun emacs-buffer-builtins--checked-subr-arity (name native &rest args)
  (condition-case nil (apply native args)
    (wrong-number-of-arguments
     (signal 'wrong-number-of-arguments (list name (length args))))))
(fset 'current-column
      (apply-partially #'emacs-buffer-builtins--checked-subr-arity
                       'current-column (symbol-function 'current-column)))
