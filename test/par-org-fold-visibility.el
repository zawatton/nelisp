;;; par-org-fold-visibility.el --- Overlapping invisibility specs -*- lexical-binding: t; -*-

(with-temp-buffer
  (insert "visible folded text")
  (let ((ov (make-overlay 9 15)))
    (overlay-put ov 'invisible '(outline drawer))
    (put-text-property 15 20 'invisible '(drawer outline))
    (dolist (spec '((outline (drawer . t))
                    ((drawer . t) outline)
                    (outline (outline . t))
                    ((outline . t) outline)
                    t nil))
      (setq-local buffer-invisibility-spec spec)
      (prin1 (list (invisible-p 1) (invisible-p 9) (invisible-p 15)
                   (invisible-p 'outline) (invisible-p 'drawer)))
      (terpri))))

;; Equal adjacent folds, a higher priority exception and a zero-width
;; overlay.  The bounded scan must also respect narrowing and text below.
(with-temp-buffer
  (insert (make-string 30 ?x))
  (dolist (entry '((3 8 a 1) (8 14 a 1) (6 7 b 2)
                   (14 14 b 3) (19 25 a 1) (26 29 b 1)))
    (let ((ov (make-overlay (car entry) (cadr entry))))
      (overlay-put ov 'invisible (nth 2 entry))
      (overlay-put ov 'priority (nth 3 entry))))
  (narrow-to-region 2 28)
  (dotimes (i 2)
    (when (= i 1) (put-text-property 12 21 'invisible 'a))
    (let ((pos (point-min)) runs)
      (while (< pos (point-max))
        (let ((end (next-single-char-property-change pos 'invisible)))
          (push (list pos end (get-char-property pos 'invisible)
                      (next-single-char-property-change
                       pos 'invisible nil (min (point-max) (+ pos 3))))
                runs)
          (unless (> end pos) (error "Non-advancing property scan"))
          (setq pos end)))
      (prin1 (nreverse runs))
      (terpri))))
