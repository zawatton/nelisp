;;; par-format-no-operand.el --- a directive without an operand signals -*- lexical-binding: t; -*-

;; (format "%s") and (error "%s") read through a missing operand and crashed.
(dolist (template '("%s" "%S" "%d" "%c" "a%s" "%5s" "%s%s" "%%%s"))
  (dolist (call (list (list 'format template) (list 'format-message template)
                      (list 'message template) (list 'error template)
                      (list 'user-error template)))
    (prin1 (cons call (condition-case err (cons 'ok (eval call t)) (error err))))
    (terpri))
  (prin1 (condition-case err (apply #'format (list template)) (error err)))
  (terpri))
