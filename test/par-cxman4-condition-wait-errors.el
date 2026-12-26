;;; par-cxman4-condition-wait-errors.el --- Condition wait error parity -*- lexical-binding: t; -*-

(prin1 (list (condition-case err (condition-wait)
               (error (list (car err) (cdr err))))
             (condition-case err (condition-wait nil)
               (error (list (car err) (cdr err))))
             (condition-case err (condition-wait nil nil)
               (error (list (car err) (cdr err))))))
(terpri)
