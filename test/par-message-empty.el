;;; -*- lexical-binding: t -*-
;; `message' with an empty, nil or ordinary format string: the value answered.
(let* ((empty (copy-sequence ""))
       (shown (list (eq (message empty) empty) (message "") (message "" 1 2) (message nil)
                    (message "a%sb" 3) (message "`q'") (message "%s" "")
                    (condition-case e (message 5) (error (car e)))
                    (let ((inhibit-message t)) (message "")))))
  (princ (format "%S %S\n" shown (current-message))))
