(defun emacs-buffer-builtins--checked-subr-arity (name native &rest args)
  (condition-case nil (apply native args)
    (wrong-number-of-arguments
     (signal 'wrong-number-of-arguments (list name (length args)))))
)
(fset 'buffer-string
      (apply-partially #'emacs-buffer-builtins--checked-subr-arity
                       'buffer-string (symbol-function 'buffer-string)))
