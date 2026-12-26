(defun replace-regexp-in-region (&rest args)
  "Replace REGEXP with REPLACEMENT in the region from START to END."
  (unless (and (<= 2 (length args)) (<= (length args) 4))
    (signal 'wrong-number-of-arguments (list '(2 . 4) (length args))))
  (let ((regexp (nth 0 args)) (replacement (nth 1 args))
        (start (nth 2 args)) (end (nth 3 args)))
    (if start
        (when (< start (point-min)) (error "Start before start of buffer"))
      (setq start (point)))
    (if end
        (when (> end (point-max)) (error "End after end of buffer"))
      (setq end (point-max)))
    (save-excursion
      (goto-char start)
      (save-restriction
        (narrow-to-region start end)
        (let ((matches 0) (case-fold-search nil))
          (while (re-search-forward regexp nil t)
            (replace-match replacement t)
            (setq matches (1+ matches)))
          (and (not (zerop matches)) matches)))))
)