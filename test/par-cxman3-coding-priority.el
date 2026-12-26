;;; -*- lexical-binding: t; -*-
(let ((before (car (coding-system-priority-list)))
      (highest (coding-system-priority-list t))
      (unchanged (set-coding-system-priority)))
  (let ((set-result (set-coding-system-priority 'utf-8 'us-ascii)))
    (prin1 (list before highest unchanged set-result
                 (car (coding-system-priority-list))
                 (condition-case e (coding-system-priority-list t t) (error (cons 'error e)))
                 (condition-case e (set-coding-system-priority 'bad-coding) (error (cons 'error e)))))
    (terpri)))
