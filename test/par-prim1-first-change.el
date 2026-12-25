;;; -*- lexical-binding: t; -*-
(with-temp-buffer
  (let (seen)
    (setq first-change-hook
          (list (lambda () (push (buffer-modified-p) seen))))
    (set-buffer-modified-p nil)
    (insert "a")
    (let ((first-count (length seen)))
      (insert "x")
      (let ((second-count (length seen)))
        (set-buffer-modified-p nil)
        (insert "b")
        (let ((final-count (length seen)))
          (prin1 (list (reverse seen) first-count second-count final-count))
          (terpri))))))
