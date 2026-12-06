;;; -*- lexical-binding: t; -*-

(with-temp-buffer
  (insert "一\r\n二\r三\n雪\r\n終")
  (goto-char 6)
  ;; Split the gap between the prefix and suffix scanned below.
  (insert "!")
  (let ((end (point-max)))
    (prin1 (list 'full (line-number-at-pos) (line-number-at-pos end)
                 (count-lines 1 end)))
    (terpri)
    (save-restriction
      (narrow-to-region 4 (- end 2))
      (goto-char (point-max))
      (prin1 (list 'narrowed (line-number-at-pos) (line-number-at-pos nil t)
                   (line-number-at-pos end) (line-number-at-pos (point-min) t)
                   (count-lines (point-min) (point-max))))
      (terpri)
      (goto-char (point-min))
      (let ((next (line-beginning-position 2))
            (same-point (point))
            (remaining (forward-line 1)))
        (prin1 (list 'motion next same-point remaining (point)))
        (terpri)))
    (goto-char 6)
    (insert "\n")
    (prin1 (list 'edited (line-number-at-pos (point-max))
                 (count-lines 1 (point-max))))
    (terpri)))

(with-temp-buffer
  (insert "a\rb\rc")
  (prin1 (list 'cr-only (line-number-at-pos) (count-lines 1 (point-max))))
  (terpri))

(defun par-gap-line-index (buffer pos widen)
  (if (fboundp 'nelisp-buffer-line-index)
      (nelisp-buffer-line-index buffer pos widen)
    (with-current-buffer buffer (line-number-at-pos pos widen))))

(defun par-gap-newline-range (beg end)
  (if (fboundp 'nelisp-buffer-newline-count-between)
      (nelisp-buffer-newline-count-between beg end)
    (save-restriction
      (widen)
      (how-many "\n" beg end))))

(with-temp-buffer
  (insert (apply #'concat (make-list 6000 "雪abc\r\n")))
  (goto-char 100)
  (let ((buffer (current-buffer))
        (beg 97)
        (end 25001))
    (prin1 (list 'index (par-gap-line-index buffer end t)
                 (par-gap-line-index buffer (- end 100) t)
                 (par-gap-line-index buffer (+ end 100) t)
                 (par-gap-newline-range beg end) (point)))
    (terpri)
    (with-temp-buffer
      (insert "abc")
      (prin1 (list 'other-buffer (par-gap-line-index buffer end t) (point)))
      (terpri))
    (insert "\n\n\n\n\n")
    (save-restriction
      (narrow-to-region 200 28000)
      (goto-char 200)
      (prin1 (list 'index-edited (par-gap-line-index buffer end nil)
                   (par-gap-line-index buffer end t)
                   (par-gap-newline-range beg end) (point)))
      (terpri))))
