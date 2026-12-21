;;; fold-margin.el --- Line motion above a folded Org outline -*- lexical-binding: t -*-

;; Run by run-fold-margin.py, once per case, as the settings must be in place
;; before the first redisplay.  FOLD_MARGIN is "SETTINGS LINES": with SETTINGS
;; t a scroll margin, conservative scrolling and a tab line are used.  A folded
;; outline of LINES lines is shown from its end, so the last row of the window
;; is shown in part; point leaves the last heading by lines and the text is
;; typed into.  The window start and point after each step are written to the
;; file WL_OUT.

;;; Code:

(defun fold-margin-say (f &rest a)
  (write-region (concat (apply #'format f a) "\n") nil (getenv "WL_OUT") t 'silent))
(run-with-timer 200 nil (lambda () (fold-margin-say "WATCHDOG") (kill-emacs 1)))

(defun fold-margin-fill (lines)
  "Insert an outline of about LINES lines of synthetic text."
  (let ((long (apply #'concat (make-list 12 "長い本文の行です、some ASCII words too; ")))
        (count 0) (day 0))
    (while (< count lines)
      (insert (format "* 2026-%02d-%02d-%s\n" (1+ (% (/ day 28) 12)) (1+ (% day 28))
                      (nth (% day 7) '("Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun"))))
      (setq count (1+ count))
      (dotimes (h 3)
        (insert (format "** 日本語の見出し%d <2026-01-%02d Thu>\n" h (1+ (% day 28))))
        (setq count (1+ count))
        (dotimes (b 4)
          (insert (if (= b 2) long "日本語の本文テキストです some body text line") "\n")
          (setq count (1+ count))))
      (setq day (1+ day)))))

(defun fold-margin-run (settings lines)
  (switch-to-buffer (generate-new-buffer "fold.org"))
  (fold-margin-fill lines)
  (org-mode)
  (org-overview)
  (goto-char (point-max))
  (redisplay t)
  (let ((steps nil))
    (dolist (step '(first up up up insert insert insert))
      (pcase step
        ('up (forward-line -1))
        ('insert (insert "x")))
      (redisplay t)
      (push (format "%s %d %d" step (window-start) (point)) steps))
    (fold-margin-say "settings %S lines %d: %s" settings lines
                     (mapconcat #'identity (nreverse steps) ", "))))

(let* ((case (read (concat "(" (or (getenv "FOLD_MARGIN") "nil 300") ")")))
       (settings (car case)))
  (when settings
    (setq-default scroll-margin 3 scroll-conservatively 101 scroll-step 1
                  scroll-preserve-screen-position 1)
    (global-tab-line-mode 1))
  (condition-case e (fold-margin-run settings (cadr case))
    (error (fold-margin-say "ERROR %S" e)))
  (fold-margin-say "DONE")
  (kill-emacs 0))

;;; fold-margin.el ends here
