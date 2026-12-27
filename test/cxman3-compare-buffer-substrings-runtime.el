(defun emacs-cc-editfns-1--checked-arity (native &rest args)
  (condition-case nil
      (apply native args)
    (wrong-number-of-arguments
     (signal 'wrong-number-of-arguments
             (list 'compare-buffer-substrings (length args))))))
(fset 'compare-buffer-substrings
      (apply-partially #'emacs-cc-editfns-1--checked-arity
                       (symbol-function 'compare-buffer-substrings)))
