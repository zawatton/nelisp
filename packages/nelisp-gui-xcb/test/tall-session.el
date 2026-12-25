;;; tall-session.el --- A session over rows of different heights -*- lexical-binding: t; -*-

;; Runs the same commands in GNU Emacs and here.  Each line of WL_OUT gives
;; the command, window start, point, window end and the position of point.

;;; Code:

(defvar tall-session-out "")
(defun tall-session-line (label)
  (let ((posn (posn-at-point)))
    (setq tall-session-out
          (concat tall-session-out
                  (format "%s start %d point %d end %d xy %S row %S\n" label (window-start) (point)
                          (window-end nil t) (posn-x-y posn) (cdr (posn-col-row posn)))))))
(defun tall-session-command (command &optional argument)
  (setq this-command command current-prefix-arg argument)
  (condition-case err (call-interactively command)
    (error (setq tall-session-out (concat tall-session-out (format "%S " (car err))))))
  (setq last-command command current-prefix-arg nil)
  (redisplay t)
  (tall-session-line (if argument (format "%s %S" command argument) (symbol-name command))))
(defun tall-session-run (label lines)
  (switch-to-buffer (generate-new-buffer label))
  (dotimes (i 200)
    (let ((line (nth (% i (length lines)) lines)))
      (insert (if (consp line) (propertize (format (car line) i) 'face (cdr line)) (format line i)) "\n")))
  (goto-char (point-min)) (redisplay t)
  (setq tall-session-out (concat tall-session-out "== " label "\n"))
  (tall-session-line "begin")
  (dotimes (_ 3) (tall-session-command 'scroll-up-command))
  (tall-session-command 'scroll-down-command)
  (dotimes (_ 25) (tall-session-command 'next-line))
  (tall-session-command 'recenter-top-bottom)
  (tall-session-command 'recenter 3) (tall-session-command 'recenter -2)
  (dotimes (_ 25) (tall-session-command 'previous-line))
  (tall-session-command 'next-line 12) (tall-session-command 'forward-char 7)
  (tall-session-command 'scroll-up-command 5) (tall-session-command 'scroll-down-command 4)
  (tall-session-command 'end-of-buffer) (tall-session-command 'previous-line 30)
  (dolist (argument '(0 10 -1)) (tall-session-command 'move-to-window-line argument))
  (tall-session-command 'beginning-of-buffer) (tall-session-command 'end-of-buffer)
  (tall-session-command 'scroll-down-command))
(run-with-timer 150 nil (lambda () (write-region (concat tall-session-out "WATCHDOG\n") nil (getenv "WL_OUT")) (kill-emacs 1)))
(run-with-timer 1 nil
  (lambda ()
    (blink-cursor-mode -1) (menu-bar-mode -1)
    (condition-case err
        (progn
          (tall-session-run "headings" '(("%d heading" :height 1.5) "%d text" "%d text" "%d text" "%d text"))
          (tall-session-run "levels" '(("%d one" :height 2.0) ("%d two" :height 1.3) "%d text" "" "%d text" "%d text" ("%d three" :height 1.1)))
          (tall-session-run "large" '(("%d all large" :height 1.6)))
          (setq tall-session-out (concat tall-session-out "DONE\n")))
      (error (setq tall-session-out (concat tall-session-out (format "ERROR %S\n" err)))))
    (write-region tall-session-out nil (getenv "WL_OUT"))
    (kill-emacs 0)))

;;; tall-session.el ends here
