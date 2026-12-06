;;; par-timer-order.el --- GNU timer queue order and dispatch -*- lexical-binding: t; -*-

(require 'timer)

(defun par-timer-print (value)
  (prin1 value)
  (terpri))

(defun par-timer-make (name time idle)
  (let ((timer (timer-create)))
    (timer-set-function timer name)
    (if idle
        (progn (timer-set-idle-time timer time) (timer-activate-when-idle timer))
      (timer-set-time timer time)
      (timer-activate timer))
    timer))

(dolist (idle '(nil t))
  (let ((timer-list nil) (timer-idle-list nil))
    (let ((later (par-timer-make 'ignore '(0 4 0 1) idle))
          (first (par-timer-make 'identity 3 idle))
          (older-tie (par-timer-make 'ignore '(8 . 2) idle))
          (newer-tie (par-timer-make 'list 4.0 idle)))
      (par-timer-print
       (mapcar (lambda (timer)
                 (cond ((eq timer later) 'later)
                       ((eq timer first) 'first)
                       ((eq timer older-tie) 'older-tie)
                       ((eq timer newer-tie) 'newer-tie)))
               (if idle timer-idle-list timer-list)))
      (par-timer-print
       (condition-case err
           (if idle (timer-activate-when-idle newer-tie) (timer-activate newer-tie))
         (error err)))
      (par-timer-print (list (cancel-timer first) (cancel-timer first)))
      (cancel-function-timers 'ignore)
      (par-timer-print (mapcar #'timer--function (if idle timer-idle-list timer-list))))))

(let* ((queue (list 'first 'drop 'keep 'drop))
       (same (delq 'absent queue))
       (removed (delq 'drop queue)))
  (par-timer-print (list (eq same queue) (eq removed queue) queue
                        (delq 'first queue) queue)))

(let ((timer-list nil) (timer-idle-list nil) (hits 0) timer)
  ;; Reset the idle trigger flag as the input loop does on entering idle.
  (setq timer (run-with-idle-timer 1 t (lambda () (setq hits (1+ hits)))))
  (internal-timer-start-idle)
  (par-timer-print (timer--triggered timer))
  (timer-event-handler timer)
  (par-timer-print (list hits (timer--triggered timer) (eq (car timer-idle-list) timer)))
  (internal-timer-start-idle)
  (timer-event-handler timer)
  (cancel-timer timer)
  (timer-event-handler timer)
  (par-timer-print (list hits timer-idle-list)))

(let ((timer-list nil) (timer-idle-list nil) (hits 0) timer)
  (setq timer (run-at-time 0.01 1 (lambda ()
                                   (setq hits (1+ hits))
                                   (cancel-timer timer))))
  (sit-for 0.05)
  (par-timer-print (list hits (memq timer timer-list)))
  (par-timer-print (with-timeout (0.01 'expired) (sit-for 0.05) 'missed))
  (par-timer-print (with-timeout (1 'expired) 'returned))
  (let* ((now (current-time))
         (string (run-at-time "2 sec" nil #'ignore))
         (relative (run-at-time 2 nil #'ignore)))
    (par-timer-print
     (mapcar (lambda (timer)
               (let ((due (timer--time timer)))
                 (and (not (time-less-p due (time-add now 2)))
                      (time-less-p due (time-add now 3)))))
             (list string relative))))
  (par-timer-print
   (condition-case err (run-at-time '(1 . 0) nil #'ignore) (error err))))
