;;; tall-scroll.el --- Scrolling over rows of different heights -*- lexical-binding: t; -*-

;; Each case puts the window start and point in place, runs one command and
;; writes the new start, point and the pixel position of point to WL_OUT.

;;; Code:

(defvar tall-scroll-out "")
(defun tall-scroll-say (format &rest arguments)
  (setq tall-scroll-out (concat tall-scroll-out (apply #'format format arguments) "\n")))
(defvar tall-scroll-commands
  '((scroll-up-command) (scroll-down-command) (scroll-up-command 5) (scroll-down-command 4)
    (recenter) (recenter 3) (recenter -2) (recenter 0) (recenter -1)
    (next-line) (next-line 14) (previous-line) (previous-line 14)
    (move-to-window-line) (move-to-window-line 0) (move-to-window-line 10) (move-to-window-line -1)
    (move-to-window-line -3) (move-to-window-line 100) (move-to-window-line -100)
    (beginning-of-buffer) (end-of-buffer)))
(defun tall-scroll-case (first rows command)
  "Show the buffer from line FIRST with point ROWS lines below and run COMMAND."
  (goto-char (point-min)) (forward-line first)
  (set-window-start (selected-window) (point))
  (forward-line rows) (redisplay t)
  (let ((ready (list (window-start) (point))) (signal nil))
    (setq last-command 'ignore this-command (car command) current-prefix-arg (cadr command))
    (condition-case err (call-interactively (car command)) (error (setq signal (car err))))
    (setq current-prefix-arg nil)
    (redisplay t)
    (tall-scroll-say "%d+%d %S: %S -> %d %d xy %S%s" first rows command ready (window-start) (point)
                     (posn-x-y (posn-at-point)) (if signal (format " %S" signal) ""))))
(defun tall-scroll-buffer (label lines &optional margin)
  "Write the cases for a buffer of 120 LINES; with MARGIN, only line motion."
  (switch-to-buffer (generate-new-buffer label))
  (when margin (setq-local scroll-margin margin))
  (dotimes (i 120)
    (let ((line (nth (% i (length lines)) lines)))
      (insert (if (consp line) (propertize (format (car line) i) 'face (cdr line)) (format line i)) "\n")))
  (tall-scroll-say "== %s" label)
  (dolist (first '(0 7 41 86 87 100))
    (dolist (rows '(0 4 12))
      (dolist (command tall-scroll-commands)
        (when (or (not margin) (eq (car command) 'move-to-window-line))
          (tall-scroll-case first rows command))))))
;; A start inside text that is hidden afterwards, as when folding: point
;; moved before it must be brought into view.
(defun tall-scroll-hidden (label height)
  (dolist (target '(0 1 3))
    (switch-to-buffer (generate-new-buffer label))
    (let ((bodies nil))
      (dotimes (i 40)
        (insert (propertize (format "%d heading\n" i) 'face (list :height height)))
        (let ((body (point)))
          (dotimes (j 20) (insert (format "body %d of %d\n" j i)))
          (push (cons body (point)) bodies)))
      (when (= target 0) (tall-scroll-say "== %s" label))
      (goto-char (point-min)) (redisplay t)
      (scroll-up 50) (redisplay t)
      (dolist (body bodies) (put-text-property (car body) (cdr body) 'invisible t))
      (redisplay t)
      (goto-char (point-min)) (forward-line (* 21 target)) (redisplay t)
      (tall-scroll-say "start inside heading 2, point on heading %d: %d %d xy %S"
                       target (window-start) (point) (posn-x-y (posn-at-point))))))
(defun tall-scroll-finish ()
  (write-region tall-scroll-out nil (getenv "WL_OUT") nil 'silent) (kill-emacs 0))
(run-with-timer 280 nil (lambda () (tall-scroll-say "WATCHDOG") (tall-scroll-finish)))
(run-with-timer 1 nil
  (lambda ()
    (blink-cursor-mode -1) (menu-bar-mode -1)
    (condition-case err
        (progn
          (tall-scroll-buffer "plain" '("%d text"))
          (tall-scroll-buffer "headings" '(("%d heading" :height 1.5) "%d text" "%d text" "%d text" "%d text"))
          (tall-scroll-buffer "levels" '(("%d one" :height 2.0) ("%d two" :height 1.3) "%d text" "" "%d text" "%d text" ("%d three" :height 1.1)))
          (tall-scroll-buffer "large" '(("%d all large" :height 1.6)))
          (tall-scroll-buffer "margin" (quote (("%d heading" :height 1.5) "%d text" "%d text" "%d text" "%d text")) 3)
          (tall-scroll-buffer "large-margin" (quote (("%d all large" :height 1.6))) 2)
          (tall-scroll-hidden "hidden" 1.0)
          (tall-scroll-hidden "hidden-tall" 1.6)
          (tall-scroll-say "DONE"))
      (error (tall-scroll-say "ERROR %S" err)))
    (tall-scroll-finish)))

;;; tall-scroll.el ends here
