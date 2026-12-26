(defun cxman3-buffer-state-checked-arity (name minimum maximum native &rest args)
  (unless (and (>= (length args) minimum) (<= (length args) maximum))
    (signal 'wrong-number-of-arguments
            (list (if (= minimum maximum) name (cons minimum maximum))
                  (length args))))
  (apply native args))
(setq cxman3-buffer-state--raw-gap-position (symbol-function 'gap-position)
      cxman3-buffer-state--raw-gap-size (symbol-function 'gap-size)
      cxman3-buffer-state--raw-not-modified (symbol-function 'not-modified))
(fset 'gap-position
      (apply-partially #'cxman3-buffer-state-checked-arity 'gap-position 0 0
                       cxman3-buffer-state--raw-gap-position))
(fset 'gap-size
      (apply-partially #'cxman3-buffer-state-checked-arity 'gap-size 0 0
                       cxman3-buffer-state--raw-gap-size))
(fset 'not-modified
      (apply-partially #'cxman3-buffer-state-checked-arity 'not-modified 0 1
                       cxman3-buffer-state--raw-not-modified))
