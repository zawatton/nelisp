(defun forward-comment (&rest args)
  (unless (= (length args) 1)
    (signal 'wrong-number-of-arguments (list 'forward-comment (length args))))
  (emacs-syntax-table-forward-comment (car args)))
