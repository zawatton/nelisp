(defun charset-priority-list (&rest args)
  "Return the list of charsets ordered by priority."
  (when (> (length args) 1)
    (signal 'wrong-number-of-arguments
            (list 'charset-priority-list (length args))))
  (let ((highestp (car args)))
    (if highestp
        (emacs-cc-charset--name
         (emacs-cc-charset--from-id (car emacs-cc-charset--ordered)))
      (mapcar (lambda (id)
                (emacs-cc-charset--name (emacs-cc-charset--from-id id)))
              emacs-cc-charset--ordered))))
