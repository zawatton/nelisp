;;; par-cxman4-idle-timer.el --- idle timer parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((normal (run-with-idle-timer 3600 nil #'ignore))
      (edge (run-with-idle-timer 0 t #'ignore)))
  (unwind-protect
      (prin1 (list (timerp normal) (timerp edge)
                   (cxman4-capture-call #'run-with-idle-timer)))
    (cancel-timer normal)
    (cancel-timer edge)))
(terpri)
