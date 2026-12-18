;;; -*- lexical-binding: t; -*-
;; The first write to a plain string: leading, interior, trailing and full runs.
(dolist (range '((0 1) (1 3) (3 4) (0 4) (2 2) (3 1)))
  (dolist (value '(nil bold (bold italic)))
    (let ((s (copy-sequence "abcd")))
      (prin1 (list range value (put-text-property (car range) (cadr range) 'face value s)
                   (mapcar (lambda (i) (text-properties-at i s)) '(0 1 2 3))))
      (terpri)
      ;; A second overlapping write must retain and split the first run.
      (put-text-property 2 4 'other t s)
      (prin1 (mapcar (lambda (i) (text-properties-at i s)) '(0 1 2 3)))
      (terpri))))
(let ((s (copy-sequence "日本語文")))
  (put-text-property 1 3 'face 'bold s)
  (prin1 (mapcar (lambda (i) (get-text-property i 'face s)) '(0 1 2 3)))
  (terpri))
