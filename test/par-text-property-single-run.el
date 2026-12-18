;;; par-text-property-single-run.el --- Updates within one existing run -*- lexical-binding: t; -*-
(dolist (initial '(nil (face nil) (face bold other 1)))
  (dolist (range '((0 2) (0 6) (2 4) (4 6) (2 6) (4 2)))
    (dolist (props '((face bold) (face nil) (face italic other 2)
                    (face bold face italic other 1)))
      (let ((s (copy-sequence "日本語abc")))
        (set-text-properties 0 6 initial s)
        (let ((changed (add-text-properties (car range) (cadr range) props s)))
          (prin1 (list initial range props changed
                       (mapcar (lambda (i) (text-properties-at i s)) '(0 1 2 3 4 5))))
          (terpri))
        ;; Subsequent overlapping writes must retain interval boundaries.
        (put-text-property 1 5 'face 'underline s)
        (prin1 (list (mapcar (lambda (i) (text-properties-at i s)) '(0 1 2 3 4 5))
                     (let ((p 0) out) (while (< p 6) (push p out)
                       (setq p (or (next-property-change p s) 6))) (nreverse out)))) (terpri)))))
