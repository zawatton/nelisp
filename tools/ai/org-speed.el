;;; org-speed.el --- time five Org operations on a fixed generated file -*- lexical-binding: t; -*-

;; GNU:      emacs --batch -Q -l tools/ai/org-speed.el -f org-speed-main
;; Runtime:  python3 tools/ai/org-speed.py  (counts instructions too)
;;
;; ORG_SPEED_N (default 2000) is the number of headings, ORG_SPEED_OPS a
;; space separated subset of "week todo columns export clock".  The clock is
;; frozen at 2026-12-26, so the agenda has the same content on every run.

;;; Code:

(require 'cl-lib)
(require 'org)
(require 'org-agenda)
(require 'org-clock)
(require 'org-colview)
(require 'ox-org)

(defconst org-speed-now (encode-time '(0 0 10 26 12 2026 nil nil 0)))

(defvar org-speed-file nil)

(defun org-speed-generate (file n)
  "Write the fixed test file of N level-1 headings to FILE."
  (let ((coding-system-for-write 'utf-8-unix))
    (with-temp-file file
      (insert "#+CATEGORY: big\n#+PROPERTY: header-args :eval no\n\n")
      (dotimes (i n)
        (insert (format "* %s item %d heading text :%s:\n"
                        (nth (% i 4) '("TODO" "DONE" "TODO" "WAIT"))
                        i (nth (% i 3) '("work" "home" "errand"))))
        (when (= 0 (% i 7))
          (insert (format "SCHEDULED: <2026-12-%02d +1w>\n" (1+ (% i 28)))))
        (when (= 0 (% i 11))
          (insert (format "DEADLINE: <2026-12-%02d>\n" (1+ (% i 28)))))
        (insert (format ":PROPERTIES:\n:Effort: %d:%02d\n:ID: id-%d\n:END:\nbody text %d [[id:id-%d][previous]] *bold*\n** sub %d\n- [ ] one\n- [X] two\n"
                        (% i 3) (% i 60) i i (max 0 (1- i)) i))))))

(defun org-speed-setup ()
  "Generate the file and visit it."
  (let ((n (string-to-number (or (getenv "ORG_SPEED_N") "2000")))
        (dir (file-name-as-directory (make-temp-file "org-speed-" t))))
    (setq org-speed-file (concat dir "big.org"))
    (org-speed-generate org-speed-file n)
    (setq org-agenda-files (list org-speed-file)
          org-agenda-window-setup 'current-window
          org-todo-keywords '((sequence "TODO" "WAIT" "|" "DONE"))
          org-export-time-stamp-file nil
          org-export-with-broken-links t
          org-id-locations-file (concat dir "ids"))
    ;; Else the IDs are printed when the process exits, which the
    ;; instruction counts would include.
    (require 'org-id)
    (remove-hook 'kill-emacs-hook 'org-id-locations-save)
    (find-file org-speed-file)))

(defun org-speed-export-end ()
  "Position after the first 100 top-level headings (GNU: about 0.4 s)."
  (save-excursion
    (goto-char (point-min))
    (or (re-search-forward "^\\* .* item 100 heading" nil t)
        (goto-char (point-max)))
    (line-beginning-position)))

(defun org-speed-run (op)
  "Run operation OP once, with the clock frozen."
  (let ((ft (symbol-function 'format-time-string))
        (dt (symbol-function 'decode-time))
        (fl (symbol-function 'float-time)))
    (cl-letf (((symbol-function 'current-time) (lambda () org-speed-now))
              ((symbol-function 'format-time-string)
               (lambda (f &optional time zone)
                 (funcall ft f (or time org-speed-now) zone)))
              ((symbol-function 'decode-time)
               (lambda (&optional time zone form)
                 (if form (funcall dt (or time org-speed-now) zone form)
                   (funcall dt (or time org-speed-now) zone))))
              ((symbol-function 'float-time)
               (lambda (&optional time) (funcall fl (or time org-speed-now)))))
      (switch-to-buffer (get-file-buffer org-speed-file))
      (goto-char (point-min))
      (pcase op
        ('week (org-agenda-list nil nil 'week))
        ('todo (org-todo-list))
        ('columns (org-columns nil "%40ITEM %TODO %5Effort{:}"))
        ('export (save-restriction
                   (narrow-to-region (point-min) (org-speed-export-end))
                   (org-export-as 'org)))
        ('clock (org-next-visible-heading 1) (org-clock-in) (org-clock-out))))))

(defun org-speed-finish (op)
  "Undo what operation OP left behind (not timed)."
  (pcase op
    ((or 'week 'todo) (org-agenda-quit))
    ('columns (org-columns-quit))
    (_ nil)))

(defun org-speed-ops ()
  (mapcar #'intern (split-string (or (getenv "ORG_SPEED_OPS")
                                     "week todo columns export clock"))))

(defun org-speed-main ()
  "Time each operation once, the first time it runs."
  (org-speed-setup)
  (dolist (op (org-speed-ops))
    (garbage-collect)
    (let ((start (current-time)))
      (org-speed-run op)
      (let ((seconds (float-time (time-subtract (current-time) start))))
        (princ (format "org-speed %s %.3f\n" op seconds))))
    (org-speed-finish op)))

(provide 'org-speed)
;;; org-speed.el ends here
