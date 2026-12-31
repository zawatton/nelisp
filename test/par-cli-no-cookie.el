;; Intentionally no lexical-binding cookie.
(defun par-cli-no-cookie-read () par-cli-no-cookie-argument)
(defun par-cli-no-cookie-call (par-cli-no-cookie-argument)
  (condition-case err (par-cli-no-cookie-read) (error (car err))))
(prin1 (list lexical-binding (par-cli-no-cookie-call 41)))
(terpri)
