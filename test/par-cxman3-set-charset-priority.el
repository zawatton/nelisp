;;; -*- lexical-binding: t; -*-
(let ((original (charset-priority-list))
      (normal nil))
  (unwind-protect
      (progn
        (setq normal (set-charset-priority 'unicode 'ascii))
        (prin1 (list normal (car (charset-priority-list))
                     (charset-priority-list t)
                     (condition-case e (set-charset-priority)
                       (error (cons 'error e)))
                     (condition-case e (set-charset-priority 'no-such-charset)
                       (error (cons 'error e)))))
        (terpri))
    (apply #'set-charset-priority original)))
