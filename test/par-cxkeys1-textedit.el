(princ (format "property=%s\n"
               (if (local-variable-if-set-p 'deactivate-mark) t nil)))
(with-temp-buffer
  (insert "edited")
  (princ (format "insert-local=%s value=%s\n"
                 (if (local-variable-p 'deactivate-mark) t nil)
                 (if deactivate-mark t nil))))
