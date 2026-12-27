(defun emacs-fileio-builtins--checked-arity (name native &rest args)
  (condition-case nil
      (apply native args)
    (wrong-number-of-arguments
     (signal 'wrong-number-of-arguments (list name (length args))))))
(fset 'get-file-buffer
      (apply-partially #'emacs-fileio-builtins--checked-arity
                       'get-file-buffer (symbol-function 'get-file-buffer)))
