(defun emacs-buffer-builtins--checked-function-arity (native &rest args)
  (condition-case nil
      (apply native args)
    (wrong-number-of-arguments
     (signal 'wrong-number-of-arguments (list (func-arity native) (length args))))))
(fset 'string-replace
      (apply-partially #'emacs-buffer-builtins--checked-function-arity
                       (symbol-function 'string-replace)))
