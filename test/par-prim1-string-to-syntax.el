;;; -*- lexical-binding: t; -*-
(with-temp-buffer
  (insert (propertize "x日本語z" 'face 'bold))
  (narrow-to-region 2 5)
  (let ((text (buffer-substring-no-properties (point-min) (1+ (point-min)))))
    (prin1 (list (eq (string-to-syntax "w") (string-to-syntax "w "))
                 (string-to-syntax "-")
                 (string-to-syntax "@")
                 (string-to-syntax (concat "(" text "14bn"))
                 (condition-case err (string-to-syntax "")
                   (error (car err))))))
  (terpri))
