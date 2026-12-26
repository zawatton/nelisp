(defun emacs-line-builtins--checked-line-motion (name native &rest args)
  (let ((n (car args)))
    (when (and args n (not (fixnump n)))
      (signal 'wrong-type-argument (list 'fixnump n))))
  (condition-case nil
      (apply native args)
    (wrong-number-of-arguments
     (signal 'wrong-number-of-arguments (list name (length args))))))
(fset 'beginning-of-line
      (apply-partially #'emacs-line-builtins--checked-line-motion
                       'beginning-of-line (symbol-function 'beginning-of-line)))
(fset 'end-of-line
      (apply-partially #'emacs-line-builtins--checked-line-motion
                       'end-of-line (symbol-function 'end-of-line)))
