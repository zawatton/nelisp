;;; minibuffer-root.el --- root and first window while the minibuffer is active  -*- lexical-binding: t -*-
(defvar mr-out "")
(defun mr-say (f &rest a) (setq mr-out (concat mr-out (apply #'format f a) "\n")))
(defun mr-w (w)
  (cond ((not (windowp w)) (format "%S" (type-of w)))
        ((window-live-p w)
         (format "%s%s" (buffer-name (window-buffer w)) (if (window-minibuffer-p w) " (minibuffer)" "")))
        (t (format "internal window over %s" (mr-w (window-child w))))))
(defun mr-report (label)
  (mr-say "%s: first %s, root %s, root of the minibuffer window %s"
          label (mr-w (frame-first-window)) (mr-w (frame-root-window))
          (mr-w (frame-root-window (minibuffer-window)))))
(run-with-timer 1 nil
 (lambda ()
   (condition-case err
       (progn
         (mr-report "idle")
         (split-window-right)
         (mr-report "two windows")
         (run-with-timer 0.5 nil
          (lambda ()
            (condition-case err
                (progn (mr-report "minibuffer") (mr-say "DONE"))
              (error (mr-say "ERROR %S" err)))
            (write-region mr-out nil (getenv "WL_OUT") nil 'silent) (kill-emacs 0)))
         (read-string "x: "))
     (error (mr-say "ERROR %S" err) (write-region mr-out nil (getenv "WL_OUT") nil 'silent) (kill-emacs 0)))))
;;; minibuffer-root.el ends here
