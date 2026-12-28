;;; par-cxdef2-builtin-headed-list-prints-as-subr.el --- list printer parity -*- lexical-binding: t; -*-

(prin1 (list (prin1-to-string (quote (builtin a . b)))
             (prin1-to-string (quote (builtin a b)))
             (prin1-to-string (quote (a builtin . b)))))
(terpri)
(prin1 (condition-case err (signal (intern "error") (list "cxdef2 error case"))
                 (error (list (car err) (cdr err)))))
(terpri)
