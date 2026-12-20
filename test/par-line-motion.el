;;; par-line-motion.el --- Vertical motion and next-line parity -*- lexical-binding: t; -*-
;; Batch part of the C-n / C-p comparison.  The GUI and the terminal are
;; compared by packages/nelisp-gui-xcb/test/run-line-motion.py.
(defun par-line-motion--row (tag start text form)
  (with-temp-buffer
    (switch-to-buffer (current-buffer))
    (insert text)
    (goto-char start)
    (setq temporary-goal-column 0 last-command nil)
    (prin1 (list tag (condition-case err (eval form t) (error (car err)))
                 (point) (current-column) (buffer-size)))
    (terpri)))
(let ((text "a long first line\nab\n\n\tone\ttwo\nlast"))
  (dolist (form '((vertical-motion 1) (vertical-motion -1) (vertical-motion 0)
                  (vertical-motion '(0 . 1)) (vertical-motion 9)
                  (next-line 1) (next-line 3) (previous-line 1)
                  (let ((line-move-visual nil)) (next-line 2))
                  (let ((goal-column 2)) (next-line 1))
                  (let ((goal-column 12)) (next-line 3))))
    (dolist (start '(1 8 18 21 22 33))
      (par-line-motion--row (list form start) start text form))))
(par-line-motion--row 'add-newline 3 "abc"
                      '(let ((next-line-add-newlines t)) (next-line 1)))
(prin1 (list 'columns (line-number-display-width)
             (line-number-display-width 'columns) (line-number-display-width t)
             (window-line-height) (posn-at-point)))
(terpri)
