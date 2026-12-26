(defun insert-buffer-substring-no-properties (&rest args)
  "Insert before point a substring of BUFFER, without text properties.
BUFFER may be a buffer or a buffer name."
  (unless (and (<= 1 (length args)) (<= (length args) 3))
    (signal 'wrong-number-of-arguments (list '(1 . 3) (length args))))
  (let ((opoint (point)))
    (apply #'insert-buffer-substring args)
    (let ((inhibit-read-only t))
      (set-text-properties opoint (point) nil))))
