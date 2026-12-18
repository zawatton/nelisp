;;; gui-startup-timer-probe.el --- First command-loop timer -*- lexical-binding: t; -*-
(defvar gui-startup-timer--start nil)
(add-hook 'window-setup-hook
          (lambda ()
            (setq gui-startup-timer--start (float-time))
            (run-at-time
             0 nil
             (lambda ()
               (let ((elapsed (- (float-time) gui-startup-timer--start)))
                 (with-temp-file (getenv "GUI_TIMER_OUT")
                   (insert (format "%.6f\n" elapsed))))))
            (run-at-time 3 nil #'kill-emacs)) t)
