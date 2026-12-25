;;; centered-start.el --- window starts after a jump -*- lexical-binding: t -*-

;; Run by run-centered-start.py in a GUI frame, under GNU Emacs to write the
;; golden file and under NeLisp to compare.  Prints the window start after
;; redisplay recentres on a far point, for several window heights.

(defun cs-out (text)
  (write-region (concat text "\n") nil (getenv "CS_OUT") t 'silent))

(defun cs-height (rows)
  "Make the window ROWS high and wait until it is."
  (set-frame-height (selected-frame)
                    (+ rows (- (frame-height) (window-body-height))))
  (let ((tries 60))
    (while (and (> tries 0) (/= (window-body-height) rows))
      (sit-for 0.1) (setq tries (1- tries))))
  (sit-for 0.3)
  (unless (= (window-body-height) rows)
    (cs-out (format "height %d not reached: %d" rows (window-body-height)))))

(defun cs-fill (kind)
  (erase-buffer)
  (let ((long (apply #'concat (make-list 12 "長い本文の行です、some ASCII words too; "))))
    (dotimes (i 300)
      (insert (pcase kind
                ('ascii (format "plain line %d" i))
                ('cjk (format "日本語の行 %d" i))
                ('mixed (if (= 0 (% i 3)) (format "日本語 %d" i) (format "ascii %d" i)))
                ('wrapped (cond ((= 0 (% i 5)) long)
                                ((= 0 (% i 2)) "日本語の本文テキストです some body text line")
                                (t (format "** heading %d" i)))))
              "\n"))))

(defun cs-rows-above ()
  "Count the screen rows from the window start to the row of point."
  (let ((target (point)) (rows 0) (more t))
    (save-excursion
      (goto-char (window-start))
      (while (and more (< rows 100))
        (let ((here (point)))
          (if (and (/= 0 (vertical-motion 1)) (< here (point)) (<= (point) target))
              (setq rows (1+ rows))
            (setq more nil)))))
    rows))

(defun cs-run ()
  (switch-to-buffer "centered-start")
  (setq truncate-lines nil)
  (insert "ab\n日\nab\n")
  (redisplay t)
  (cs-out (format "fallback %s" (let ((font (font-at 4))) (and font (font-get font :family)))))
  (dolist (rows '(20 25 28 30 34))
    (cs-height rows)
    (dolist (kind '(ascii cjk mixed wrapped))
      (cs-fill kind)
      (dolist (place '(end middle))
        (goto-char (point-min))
        (redisplay t)
        (if (eq place 'end) (goto-char (point-max))
          (forward-line 150))
        (redisplay t)
        ;; Our CJK glyphs are narrower than GNU's, so a long CJK line wraps at
        ;; other characters; there the number of rows above point must agree.
        (cs-out (if (eq kind 'wrapped)
                    (format "%d %s %s %d rows above" rows kind place (cs-rows-above))
                  (format "%d %s %s %d" rows kind place (window-start)))))))
  (cs-out "done"))

(run-with-timer 2 nil (lambda ()
                        (condition-case err (cs-run)
                          (error (cs-out (format "error %S" err))))
                        (set-buffer-modified-p nil)
                        (kill-emacs 0)))
