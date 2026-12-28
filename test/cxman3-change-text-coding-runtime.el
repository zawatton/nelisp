(defun coding-system-change-text-conversion (&rest args)
  "Return a coding system which differs from CODING-SYSTEM in text conversion.
The returned coding system converts text by CODING
but end-of-line as the same way as CODING-SYSTEM.
If CODING is nil, the returned coding system detects
how text is formatted automatically while decoding."
  (unless (= (length args) 2)
    (signal 'wrong-number-of-arguments (list '(2 . 2) (length args))))
  (let ((coding-system (car args))
        (coding (cadr args)))
    (let ((eol-type (coding-system-eol-type coding-system)))
      (coding-system-change-eol-conversion
       (if coding coding 'undecided)
       (if (numberp eol-type) (aref [unix dos mac] eol-type))))))
