(defun buffer-string (&rest arguments)
  "Return the accessible current buffer contents, with properties."
  (when arguments
    (signal 'wrong-number-of-arguments
            (list 'buffer-string (length arguments))))
  (buffer-substring (point-min) (point-max)))
