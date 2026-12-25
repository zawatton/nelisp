;;; auto-hscroll.el --- Horizontal scrolling of truncated lines -*- lexical-binding: t; -*-
;; Run by run-auto-hscroll.py.  Writes one line per step to the file WL_OUT:
;; the case, the scroll, the x of point and the positions shown at the left
;; edge of the first rows, which tell whether the text itself was scrolled.
(defvar auto-hscroll-gui nil)
(defun auto-hscroll-say (format &rest arguments)
  (let ((coding-system-for-write 'utf-8))
    (write-region (concat (apply #'format format arguments) "\n") nil
                  (getenv "WL_OUT") t 'silent)))
(defun auto-hscroll-x (&optional position)
  ;; At the end of a full row GNU Emacs answers with a place in the fringe.
  (let ((posn (posn-at-point position)))
    (and posn (min (car (posn-x-y posn)) (window-body-width nil t)))))
(defun auto-hscroll-left (rows)
  (let ((height (if auto-hscroll-gui (frame-char-height) 1)) (left nil))
    (dotimes (row rows)
      (push (posn-point (posn-at-x-y (if auto-hscroll-gui 12 1)
                                     (+ (* row height) (/ height 2))))
            left))
    (nreverse left)))
(defun auto-hscroll-at (tag position &optional no-x no-left)
  (goto-char position) (redisplay t)
  (auto-hscroll-say "%s %d: hscroll %d x %S left %S" tag position (window-hscroll)
                    (if no-x '- (auto-hscroll-x))
                    (if no-left '- (auto-hscroll-left 6))))
(defun auto-hscroll-buffer (text)
  (switch-to-buffer (generate-new-buffer "hs")) (setq truncate-lines t)
  (insert text) (goto-char 1) (set-window-hscroll nil 0) (redisplay t))
(defun auto-hscroll-words (count)
  (mapconcat (lambda (k) (format "h%03d" k)) (number-sequence 1 count) " "))

(defun auto-hscroll-rule ()
  (dolist (setting '((5 0) (0 0) (5 1) (5 10) (5 0.25) (10 0) (5 0 nil)))
    (auto-hscroll-buffer (concat (make-string 400 ?x) "\nshort\n"))
    (let ((hscroll-margin (car setting)) (hscroll-step (cadr setting))
          (auto-hscroll-mode (null (cddr setting))) (result nil))
      (dolist (column '(70 74 75 76 79 80 81 100 120 119 85 60 40 20 5 0 300 400))
        ;; With no margin a terminal GNU Emacs does not scroll back at all,
        ;; and point stays hidden.  That is not copied.
        (unless (and (not auto-hscroll-gui) (eql hscroll-margin 0)
                     (memql column '(85 60 40 20 5 0)))
          (goto-char (1+ column)) (redisplay t) (push (window-hscroll) result)))
      (auto-hscroll-say "rule %S: %S" setting (nreverse result)))))

(defun auto-hscroll-hand ()
  (auto-hscroll-buffer (concat (make-string 400 ?x) "\n\n" (make-string 10 ?y) "\n"))
  (set-window-hscroll nil 30) (redisplay t) (auto-hscroll-at "hand kept" 1)
  (auto-hscroll-at "hand moved" 2)
  (goto-char 51) (redisplay t) (set-window-hscroll nil 40)
  (auto-hscroll-at "hand visible" 51)
  (auto-hscroll-say "x %S %S %S visible %S %S %S" (auto-hscroll-x 61)
                    (auto-hscroll-x 41) (auto-hscroll-x 30)
                    (pos-visible-in-window-p 30) (pos-visible-in-window-p 61 nil t)
                    (pos-visible-in-window-p 30 nil t))
  (auto-hscroll-say "vertical-motion %S"
                    (save-excursion (vertical-motion '(3 . 0)) (point)))
  (goto-char 1) (set-window-hscroll nil 0) (redisplay t) (scroll-left 20 t)
  (dolist (position '(1 101 1)) (auto-hscroll-at "lower limit" position))
  (scroll-right 20 t)
  (dolist (position '(2 101 1)) (auto-hscroll-at "no limit" position))
  ;; A window that wraps lines cuts them while it is scrolled.
  (setq truncate-lines nil) (set-window-hscroll nil 20) (redisplay t)
  (dolist (position '(1 60 180 100 150))
    ;; `posn-at-x-y' does not know wrapped lines in a terminal yet.
    (auto-hscroll-at "wrapped" position nil
                     (and (not auto-hscroll-gui) (= position 150)))
    (when (= position 100) (set-window-hscroll nil 0) (redisplay t))))

(defun auto-hscroll-mixed ()
  (require 'org)
  (auto-hscroll-buffer
   (concat "* Heading " (auto-hscroll-words 40) "\n"
           (mapconcat (lambda (k) (format "*b%02d* /i%02d/ =c%02d=" k k k))
                      (number-sequence 1 12) " ")
           "\na\tb\tc\td " (make-string 130 ?t) "\tz\nshort\n\n* Folded "
           (make-string 150 ?f) "\nhidden\nmore\n* Next heading\n"))
  (org-mode) (setq truncate-lines t) (font-lock-ensure)
  (search-forward "Folded") (org-cycle) (goto-char 1) (redisplay t)
  (let* ((line (lambda (text) (goto-char 1) (search-forward text) (line-beginning-position)))
         (head 1) (markup (funcall line "*b01")) (tabs (funcall line "a\tb"))
         (fold (funcall line "Folded")))
    (dolist (c '(0 60 79 100 150 90 20)) (auto-hscroll-at "heading" (+ head c)))
    (dolist (c '(60 100 170 40 0)) (auto-hscroll-at "markup" (+ markup c)))
    (dolist (c '(10 60 100 137 138 4)) (auto-hscroll-at "tabs" (+ tabs c)))
    (dolist (c '(60 100 159 30)) (auto-hscroll-at "fold" (+ fold c)))
    ;; Both editors show a column of the same width then.
    (setq-local display-line-numbers-width 4 display-line-numbers t)
    (dolist (c '(0 70 100 30)) (auto-hscroll-at "numbers" (+ head c) nil t))
    (setq-local display-line-numbers nil auto-hscroll-mode 'current-line)
    ;; `posn-at-point' of GNU Emacs is wrong in this mode.
    (dolist (c '(0 100 150 0)) (auto-hscroll-at "current-line" (+ head c) t))
    (auto-hscroll-at "current-line" (+ markup 120) t)
    (auto-hscroll-at "current-line" (+ tabs 100) t)
    (auto-hscroll-at "current-line" (+ head 100) t)))

(defun auto-hscroll-japanese ()
  (auto-hscroll-buffer
   (concat (apply #'concat (make-list 12 "長い本文の行です、some words; ")) "\nshort\n"))
  (dolist (column '(20 45 90 150 210 105 10 0))
    (if (not auto-hscroll-gui) (auto-hscroll-at "japanese" (1+ column))
      ;; The numbers depend on the advance of the fallback font.
      (goto-char (1+ column)) (redisplay t)
      (let ((x (auto-hscroll-x)) (left (car (auto-hscroll-left 1))))
        (auto-hscroll-say "japanese %d: inside %S scrolled %S text %S" column
                          (and x (<= 0 x (window-body-width nil t)))
                          (> (window-hscroll) 0) (> left 2))))))

(defun auto-hscroll-key (key)
  (let ((command (key-binding (kbd key))))
    (setq this-command command last-command-event (aref (kbd key) 0))
    (run-hooks 'pre-command-hook) (call-interactively command)
    (run-hooks 'post-command-hook) (setq last-command this-command) (redisplay t)
    (auto-hscroll-say "key %s: hscroll %d line %d column %d x %S left %S" key
                      (window-hscroll) (line-number-at-pos) (current-column)
                      (auto-hscroll-x) (auto-hscroll-left 6))))
(defun auto-hscroll-keys ()
  (auto-hscroll-buffer
   (concat (make-string 300 ?x) "\nshort\n" (auto-hscroll-words 50) "\n"
           (auto-hscroll-words 50) "\n\n" (make-string 200 ?y) "\n"))
  (mapc #'auto-hscroll-key '("C-e" "C-b" "C-a" "C-e" "C-n" "C-p" "a" "b" "C-a"))
  (goto-char 420) (redisplay t)
  (mapc #'auto-hscroll-key '("C-n" "C-n" "C-n" "C-p" "C-p" "C-p" "C-p" "C-n"))
  (end-of-line) (insert (make-string 60 ?z)) (redisplay t)
  (mapc #'auto-hscroll-key (append (make-list 16 "a") '("DEL" "RET" "b")))
  ;; The positions of the rows below an edit, without any scroll.
  (auto-hscroll-buffer (concat "xxxx\nwwwww\n" (make-string 60 ?v) "\n\nyyyy\nz\n"))
  (goto-char 5) (redisplay t)
  (mapc #'auto-hscroll-key '("a" "a" "DEL" "DEL" "a" "C-b" "C-d" "DEL")))

;; Lines that would fit as plain text, but are shown wider.
(defun auto-hscroll-shown ()
  (dolist (kind '(prefix local-prefix display before-string joined tall))
    (auto-hscroll-buffer (concat (make-string 60 ?x) "\n" (make-string 60 ?y) "\nshort\n"))
    (let ((wide (make-string 45 ?-)))
      (pcase kind
        ('prefix (put-text-property 62 122 'line-prefix wide))
        ('local-prefix (setq-local line-prefix wide))
        ('display (put-text-property 64 65 'display wide))
        ('before-string (overlay-put (make-overlay 64 65) 'before-string wide))
        ('joined (put-text-property 61 62 'invisible t))
        ('tall (put-text-property 62 122 'face '(:height 2.0)))))
    (redisplay t)
    ;; GNU Emacs leaves point hidden when it returns to a line start before
    ;; such an overlay string.  That is not copied.
    (dolist (column (if (eq kind 'before-string) '(0 5 20 28 31 45 60 10)
                      '(0 5 20 28 31 45 60 10 0)))
      (auto-hscroll-at (format "shown %s" kind) (+ 62 column) nil t))
    (goto-char 1) (redisplay t) (goto-char 87) (redisplay t)
    (dotimes (_ 12)
      (let ((last-command-event ?a)) (call-interactively #'self-insert-command))
      (redisplay t))
    (auto-hscroll-say "shown %s typed: hscroll %d x %S" kind (window-hscroll)
                      (auto-hscroll-x))))

(defun auto-hscroll-run ()
  (setq auto-hscroll-gui (display-graphic-p))
  (condition-case err
      (progn (auto-hscroll-rule) (auto-hscroll-hand) (auto-hscroll-mixed)
             (auto-hscroll-japanese) (auto-hscroll-keys)
             (auto-hscroll-shown))
    (error (auto-hscroll-say "ERROR %S" err)))
  (auto-hscroll-say "DONE") (kill-emacs 0))
(run-with-timer 80 nil (lambda () (auto-hscroll-say "WATCHDOG") (kill-emacs 1)))
(run-with-timer 1 nil (lambda () (blink-cursor-mode -1) (menu-bar-mode -1)
                        (set-frame-size (selected-frame) 80 23)
                        (run-with-timer 1 nil #'auto-hscroll-run)))
