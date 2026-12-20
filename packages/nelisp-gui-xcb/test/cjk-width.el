;;; cjk-width.el --- Width of Japanese text in a GUI window -*- lexical-binding: t -*-
;; Run by run-cjk-width.py.  Writes the x of characters and the starts of wrapped
;; rows to the file WL_OUT.  Row heights are left out: they differ still.
(defun cjk-width-say (format &rest arguments)
  (let ((coding-system-for-write 'utf-8))
    (write-region (concat (apply #'format format arguments) "\n") nil
                  (getenv "WL_OUT") t 'silent)))
(defun cjk-width-run ()
  (let ((line (apply #'concat (make-list 14 "長い本文の行です、ab; カナ"))))
    (dolist (face '(nil default bold font-lock-comment-face (:height 1.5) (:foreground "red")))
      (dolist (cut '(t nil))
        (switch-to-buffer (generate-new-buffer "cjk")) (setq truncate-lines cut)
        (insert (if face (propertize line 'face face) line) "\nshort\n")
        (goto-char 1) (redisplay t)
        (cjk-width-say "%S cut %S: x %S" face cut
                       (mapcar (lambda (position)
                                 (let ((posn (posn-at-point position)))
                                   (and posn (car (posn-x-y posn)))))
                               '(1 2 3 9 10 11 12 13 16 20 30 35 40)))
        (unless cut
          (cjk-width-say "%S rows %S" face
                         (let ((starts nil))
                           (dotimes (_ 4) (vertical-motion 1) (push (point) starts))
                           (nreverse starts))))))))
(run-with-timer 80 nil (lambda () (cjk-width-say "WATCHDOG") (kill-emacs 1)))
(run-with-timer 1 nil
  (lambda ()
    (blink-cursor-mode -1) (menu-bar-mode -1) (set-frame-size (selected-frame) 80 23)
    (run-with-timer 1 nil
      (lambda ()
        (condition-case err (cjk-width-run) (error (cjk-width-say "ERROR %S" err)))
        (cjk-width-say "DONE") (kill-emacs 0)))))
