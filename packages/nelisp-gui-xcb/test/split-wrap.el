;;; split-wrap.el --- Line wrapping in side-by-side windows -*- lexical-binding: t; -*-

;; Windows split side by side wrap long lines at their own width, also when
;; the window was painted whole before the split.  The run starts with two
;; files, so the first layout splits one of the two startup windows.  For four
;; layouts the screen-line starts, posn-at-point of every tenth character and
;; the positions reached by next-line are written in each window.
;; run-split-wrap.py compares them with GNU Emacs 31.1.

;;; Code:

(defun split-wrap-say (f &rest a) (write-region (concat (apply #'format f a) "\n") nil (getenv "WL_OUT") t 'silent))
(run-with-timer 100 nil (lambda () (split-wrap-say "WATCHDOG") (kill-emacs 1)))

(defun split-wrap-window (name)
  (goto-char (point-min))
  (let ((starts (list (point))))
    (while (and (< (point) (point-max)) (= (vertical-motion 1) 1))
      (push (point) starts))
    (split-wrap-say "%s starts %S" name (nreverse starts)))
  (let (cells)
    (dolist (c '(1 11 21 31 41 51 61 71 81 91 101 111 121))
      (push (cons c (let ((p (posn-at-point c))) (and p (posn-col-row p)))) cells))
    (split-wrap-say "%s posn %S" name (nreverse cells)))
  (goto-char (point-min))
  (let (moves)
    (dotimes (_ 4) (next-line 1) (push (point) moves))
    (split-wrap-say "%s next-line %S" name (nreverse moves))))

(defun split-wrap-run ()
  (setq-default truncate-lines nil)
  (setq truncate-partial-width-windows nil)
  (dolist (layout '(startup-right right right-right right-below))
    (if (eq layout 'startup-right)
        (select-window (frame-first-window))
      (delete-other-windows))
    (switch-to-buffer (get-buffer-create "split-wrap"))
    (erase-buffer)
    (insert (make-string 125 ?x) "\nshort\n" (make-string 60 ?y) "\n")
    ;; Paint the single window first: the split must replace its widths.
    (redisplay t)
    (pcase layout
      ('right (split-window-right))
      ('right-right (split-window-right) (split-window-right))
      ('right-below (split-window-right) (split-window-below))
      ;; The two windows of the files given at startup, the upper one split.
      ('startup-right (split-window-right)))
    (redisplay t)
    (let ((index 0))
      (dolist (w (window-list nil 'never))
        ;; Only the windows of this buffer; a startup file may keep one.
        (when (eq (window-buffer w) (get-buffer "split-wrap"))
         (with-selected-window w
          (redisplay t)
          (split-wrap-window (format "%s/%d" layout index)))
         (setq index (1+ index))))))
  (split-wrap-say "DONE")
  (kill-emacs 0))

(run-with-timer 2 nil (lambda ()
                        (condition-case err (split-wrap-run)
                          (error (split-wrap-say "ERROR %S" err) (kill-emacs 1)))))

;;; split-wrap.el ends here
