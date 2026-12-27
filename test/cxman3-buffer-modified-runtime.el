(defun emacs-buffer-builtins--checked-subr-arity (name native &rest args)
  (condition-case nil
      (apply native args)
    (wrong-number-of-arguments
     (signal 'wrong-number-of-arguments (list name (length args))))))
(fset 'buffer-modified-p
      (apply-partially #'emacs-buffer-builtins--checked-subr-arity
                       'buffer-modified-p (symbol-function 'buffer-modified-p)))
(fset 'set-buffer-modified-p
      (apply-partially #'emacs-buffer-builtins--checked-subr-arity
                       'set-buffer-modified-p (symbol-function 'set-buffer-modified-p)))
