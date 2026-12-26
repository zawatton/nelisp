;;; par-cxman4-timers.el --- Timer parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1
 (let ((timer (run-at-time 3600 nil #'ignore))
       (immediate (run-at-time 0 nil #'ignore)))
   (unwind-protect
       (list (list (timerp timer) (timerp nil) (timerp 17))
             (list (cancel-timer timer) (cancel-timer timer)
                   (cxman4-capture-call #'cancel-timer 17))
             (list (timerp (run-at-time 3600 nil #'ignore))
                   (timerp (run-at-time 0 nil #'ignore))
                   (cxman4-capture-call #'run-at-time "bad" nil #'ignore)))
     (cancel-timer immediate))))
(terpri)
