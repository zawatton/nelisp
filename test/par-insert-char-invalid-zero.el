(with-temp-buffer
  (condition-case err
      (insert-char -1 0)
    (error (princ (format "%S\\n" err)))))
