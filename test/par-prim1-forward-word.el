;;; -*- lexical-binding: t; -*-
(with-temp-buffer
  (insert (propertize "x alpha/語 日本語 beta z" 'face 'bold))
  (narrow-to-region 3 (1- (point-max)))
  (let ((parse-sexp-lookup-properties t))
    (put-text-property 8 9 'syntax-table (string-to-syntax "w"))
    (goto-char (point-min))
    (prin1 (mapcar (lambda (n) (list (forward-word n) (point))) '(1 1 1 -2 -9 0)))
    (terpri)
    (let ((ov (make-overlay 3 6)))
      (overlay-put ov 'field 'prompt)
      (goto-char 4)
      (prin1 (list (forward-word 1) (point)))))
  (terpri))

(with-temp-buffer
  (insert (propertize "x alpha beta z" 'face 'bold))
  (narrow-to-region 3 14)
  (put-text-property 3 6 'field 'prompt)
  (goto-char 4)
  (prin1 (list (forward-word 1) (point)
               (forward-word 1) (point)))
  (terpri))
