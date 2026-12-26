;;; par-cxman4-seconds-to-string-parity.el --- Duration rendering -*- lexical-binding: t; -*-
(require 'time-date)

(prin1 (seconds-to-string 3661)) (terpri)
(prin1 (seconds-to-string 0)) (terpri)
(prin1 (condition-case err (seconds-to-string "bad")
         (error (list (car err) (cdr err))))) (terpri)
