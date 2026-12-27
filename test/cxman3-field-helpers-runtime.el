(defun delete-field (&rest arguments)
  "Delete the field surrounding POS."
  (unless (<= (length arguments) 1)
    (signal 'wrong-number-of-arguments (list 'delete-field (length arguments))))
  (let* ((p (or (car arguments) (point)))
         (bounds (emacs-cc-editfns-1--field-bounds p)))
    (delete-region (car bounds) (cdr bounds))))
(defun field-string-no-properties (&rest arguments)
  "Return the contents of the field surrounding POS without text properties."
  (unless (<= (length arguments) 1)
    (signal 'wrong-number-of-arguments
            (list 'field-string-no-properties (length arguments))))
  (let* ((p (or (car arguments) (point)))
         (bounds (emacs-cc-editfns-1--field-bounds p)))
    (buffer-substring-no-properties (car bounds) (cdr bounds))))
