;;; -*- lexical-binding: t; -*-
(with-temp-buffer
  (setenv "SECRET" "12345")
  (let ((process-environment (cons "EXPORT=value" process-environment)))
    (prin1 (list (and (member "EXPORT=value" process-environment) t)
                 (and (member "EXPORT=value"
                              (default-toplevel-value 'process-environment)) t)
                 (and (member "EXPORT=value"
                              (default-value 'process-environment)) t)))
    (terpri)))
