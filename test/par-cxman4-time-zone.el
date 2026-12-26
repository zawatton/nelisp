;;; par-cxman4-time-zone.el --- Explicit time zone parity -*- lexical-binding: t; -*-
(set-time-zone-rule "UTC0")

(prin1 (current-time-zone 0 "UTC"))
(terpri)
(prin1 (current-time-zone -1 "UTC"))
(terpri)
(prin1 (list (condition-case err (current-time-zone)
               (error (list (car err) (if (eq (car err) 'wrong-number-of-arguments) (cddr err) (cdr err)))))
             (condition-case err (current-time-zone 0 "UTC" nil)
               (error (list (car err) (if (eq (car err) 'wrong-number-of-arguments) (cddr err) (cdr err)))))))
(terpri)
