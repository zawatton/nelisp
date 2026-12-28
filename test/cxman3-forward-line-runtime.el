(defun emacs-buffer-builtins--checked-subr-arity (name native &rest args)
  (condition-case nil
      (apply native args)
    (wrong-number-of-arguments
     (signal 'wrong-number-of-arguments (list name (length args))))))
(fset 'forward-line
      (apply-partially #'emacs-buffer-builtins--checked-subr-arity
                       'forward-line (symbol-function 'forward-line)))
