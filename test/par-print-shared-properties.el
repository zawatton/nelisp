;;; par-print-shared-properties.el --- labels inside text properties -*- lexical-binding: t -*-

;;; Code:

(let* ((value (list 'a 'b))
       (string (concat (propertize "abcde" 'test value) "fg" (propertize "hij" 'test value)))
       (plain (copy-sequence "xyz")))
  (dolist (print-circle '(t nil))
    (prin1 string)
    (terpri)
    (prin1 (list value plain plain string string))
    (terpri)))

;;; par-print-shared-properties.el ends here
