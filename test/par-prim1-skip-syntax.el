;;; -*- lexical-binding: t; -*-
(with-temp-buffer
  (insert (propertize "x αab/日yz" 'face 'bold))
  (narrow-to-region 3 (1- (point-max)))
  (goto-char (point-max))
  (prin1 (list (skip-syntax-backward "w") (point)
               (skip-syntax-backward "^w") (point)))
  (terpri)
  (let ((parse-sexp-lookup-properties t))
    (put-text-property 6 7 'syntax-table (string-to-syntax "w"))
    (goto-char (point-max))
    (prin1 (list (skip-syntax-backward "w" (copy-marker 4)) (point))))
  (terpri))

(with-temp-buffer
  (insert "  " (make-string 384 ?日) "abc!")
  (narrow-to-region 3 (point-max))
  (goto-char (1- (point-max)))
  (prin1 (list (skip-syntax-backward "w") (point)))
  (terpri)
  (put-text-property (+ (point-min) 10) (+ (point-min) 11)
                     'syntax-table (string-to-syntax "."))
  (let ((parse-sexp-lookup-properties t))
    (goto-char (+ (point-min) 20))
    (prin1 (list (skip-syntax-backward "w") (point)))
    (terpri)))

(with-temp-buffer
  (insert (make-string 384 ?a) "!")
  (goto-char 351)
  (insert "B")
  (prin1 (list (skip-syntax-backward "w" 341) (point)))
  (terpri))
