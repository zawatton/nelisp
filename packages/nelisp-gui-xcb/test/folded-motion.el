;;; folded-motion.el --- C-n straight after folding an Org buffer -*- lexical-binding: t; -*-
;; Run by run-folded-motion.py.  Each step moves down one heading and redraws.
;; The screen does not scroll, so after the first step nothing new is shown.
(defvar folded-motion--calls 0)
(defun folded-motion--say (text)
  (let ((coding-system-for-write 'utf-8))
    (write-region (concat text "\n") nil (getenv "FM_OUT") t 'quiet)))
(defun folded-motion--mark (tag)
  "Publish TAG and sleep; the runner reads its counter during the sleep."
  (write-region tag nil (getenv "FM_MARK") nil 'quiet)
  (sleep-for 0.04))
(defun folded-motion--run ()
  (require 'org)
  (set-buffer (get-buffer-create "folded"))
  (dotimes (i 80)
    (insert (format "* Heading %d\n" i))
    ;; Longer than a jit-lock chunk, or colouring one heading colours the next.
    (dotimes (j 90) (insert (format "Body *%d* of =%d= with /some/ text.\n" j i))))
  (org-mode)
  (advice-add 'jit-lock-fontify-now :before
              (lambda (&rest _) (setq folded-motion--calls
                                      (1+ folded-motion--calls))))
  ;; The runner attaches before anything is coloured.  After folding there must
  ;; be no pause: one more redisplay would let the display settle by itself.
  (folded-motion--mark (format "pid %d" (emacs-pid)))
  (sleep-for 0.3)
  (setq folded-motion--calls 0)
  (switch-to-buffer "folded")
  (org-overview)
  (goto-char (point-min))
  (redisplay t)
  (folded-motion--say (format "colours %S" (> folded-motion--calls 0)))
  (dotimes (i 12)
    (setq folded-motion--calls 0)
    (folded-motion--mark (format "%d a" i))
    (setq this-command 'next-line)
    (run-hooks 'pre-command-hook)
    (call-interactively 'next-line)
    (run-hooks 'post-command-hook)
    (setq last-command 'next-line)
    (redisplay)
    (folded-motion--mark (format "%d b" i))
    (folded-motion--say (format "step %d line %d calls %d" i
                                (line-number-at-pos) folded-motion--calls)))
  (folded-motion--say "DONE"))
(run-with-timer 90 nil (lambda () (folded-motion--say "TIMEOUT") (kill-emacs 1)))
(run-with-timer
 2 nil
 (lambda ()
   (blink-cursor-mode -1)
   (condition-case err (folded-motion--run)
     (error (folded-motion--say (format "ERROR %S" err))))
   (kill-emacs 0)))
