;;; margin-end.el --- Scroll margin at the end of the text -*- lexical-binding: t; -*-

;; The text leaves -1 to 4 free rows in the window.  Point reaches its end in
;; four ways; the lines by which the window start moved are written.
;; run-margin-end.py compares them with GNU Emacs 31.1.

;;; Code:

(defun margin-end-say (f &rest a) (write-region (concat (apply #'format f a) "\n") nil (getenv "WL_OUT") t 'silent))
(run-with-timer 100 nil (lambda () (margin-end-say "WATCHDOG") (kill-emacs 1)))
(defun margin-end-run ()
  (dolist (settings '((3 0) (3 101) (3 5) (0 0)))
    (setq-default scroll-margin (car settings) scroll-conservatively (cadr settings))
    (dolist (free '(4 3 2 1 0 -1))
      (dolist (newline '(nil t))
        (dolist (how '(jump down step insert))
          (switch-to-buffer (generate-new-buffer "margin-end"))
          (let* ((height (window-body-height)) (rows (- height free)) start)
            (dotimes (i 40) (insert (format "before %d\n" i)))
            (setq start (point))
            ;; ROWS screen rows from START; a final newline adds the last, empty one.
            (dotimes (i (1- rows)) (insert (format "row %d" i) (if (and (not newline) (= i (- rows 1))) "" "\n")))
            (unless newline (insert "last"))
            (goto-char start) (forward-line 8) (set-window-start nil start) (redisplay t)
            (let ((kept (= start (window-start))))
              (pcase how
                ('jump (goto-char (point-max)))
                ('down (goto-char (point-max)) (forward-line -4) (redisplay t)
                       (dotimes (_ 4) (forward-line 1) (redisplay t)))
                ('step (goto-char (point-max)) (forward-line -1) (redisplay t) (goto-char (point-max)))
                ('insert (goto-char (point-max)) (forward-line -5) (redisplay t)
                         (goto-char (point-max)) (insert "x")))
              (redisplay t)
              (margin-end-say "%S free %d newline %S %s: kept %S, start moved %d lines" settings free newline how kept
                        (* (if (< (window-start) start) -1 1) (count-lines start (window-start)))))))))))
(run-with-timer 1 nil
  (lambda ()
    (blink-cursor-mode -1) (menu-bar-mode -1) (set-frame-size (selected-frame) 80 23)
    (run-with-timer 1 nil (lambda () (condition-case e (margin-end-run) (error (margin-end-say "ERROR %S" e))) (margin-end-say "DONE") (kill-emacs 0)))))

;;; margin-end.el ends here
