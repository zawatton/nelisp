(princ (format "%S\n"
             (condition-case err
                 (with-temp-buffer (insert-char -1 0))
               (error err))))
