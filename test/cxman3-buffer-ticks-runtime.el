(defun emacs-buffer-builtins--checked-subr-arity (name native &rest args)
  (condition-case nil
      (apply native args)
    (wrong-number-of-arguments
     (signal 'wrong-number-of-arguments (list name (length args))))))
(fset 'buffer-modified-tick
      (apply-partially #'emacs-buffer-builtins--checked-subr-arity
                       'buffer-modified-tick (symbol-function 'buffer-modified-tick)))
(fset 'buffer-chars-modified-tick
      (apply-partially #'emacs-buffer-builtins--checked-subr-arity
                       'buffer-chars-modified-tick (symbol-function 'buffer-chars-modified-tick)))
