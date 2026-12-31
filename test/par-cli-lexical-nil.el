;;; -*- lexical-binding: nil; -*-
(defun par-cli-dynamic-read () par-cli-dynamic-argument)
(defun par-cli-dynamic-call (par-cli-dynamic-argument)
  (condition-case err (par-cli-dynamic-read) (error (car err))))
(prin1 (list lexical-binding (par-cli-dynamic-call 37)))
(terpri)
