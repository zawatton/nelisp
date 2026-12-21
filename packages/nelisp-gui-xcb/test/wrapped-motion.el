;;; wrapped-motion.el --- Line motion over wrapped Japanese lines -*- lexical-binding: t; -*-

;; Every third line is long enough to take several screen rows.  The motion
;; counts screen rows, also without a current display matrix.
(defvar vm "")
(defun vm-say (f &rest a) (setq vm (concat vm (apply #'format f a) "\n")))
(run-with-timer 1 nil (lambda ()
 (blink-cursor-mode -1) (menu-bar-mode -1)
 (condition-case err
  (let ((long (concat "%d " (apply #'concat (make-list 12 "長い行の折り返し")))))
   (switch-to-buffer (generate-new-buffer "wrapped"))
   (dotimes (i 200) (insert (format (if (= 0 (% i 3)) long "%d 短い行") i) "\n"))
   (goto-char (point-max)) (redisplay t)
   (vm-say "end: start %d point %d" (window-start) (point))
   (save-excursion (vm-say "vertical-motion -30 moved %S to %d" (vertical-motion -30) (point)))
   (save-excursion (vm-say "vertical-motion (0 . -30) moved %S to %d" (vertical-motion (cons 0 -30)) (point)))
   (setq this-command 'previous-line current-prefix-arg 30)
   (call-interactively 'previous-line)
   (vm-say "after previous-line 30: start %d point %d" (window-start) (point))
   (redisplay t)
   (setq this-command 'next-line current-prefix-arg 20)
   (call-interactively 'next-line)
   (vm-say "after next-line 20: start %d point %d" (window-start) (point))
   (vm-say "DONE"))
  (error (vm-say "ERROR %S" err)))
 (write-region vm nil (getenv "WL_OUT")) (kill-emacs 0)))
