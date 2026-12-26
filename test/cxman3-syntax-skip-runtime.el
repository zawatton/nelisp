(defun emacs-buffer-builtins--checked-subr-arity (name native &rest args)
  (condition-case nil
      (apply native args)
    (wrong-number-of-arguments
     (signal 'wrong-number-of-arguments (list name (length args))))))
(fset 'skip-syntax-forward
      (apply-partially #'emacs-buffer-builtins--checked-subr-arity
                       'skip-syntax-forward (symbol-function 'skip-syntax-forward)))
(fset 'skip-syntax-backward
      (apply-partially #'emacs-buffer-builtins--checked-subr-arity
                       'skip-syntax-backward (symbol-function 'skip-syntax-backward)))
