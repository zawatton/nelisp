;;; -*- lexical-binding: t; -*-
(with-temp-buffer
  (insert (propertize "x日本 abbc! endz" 'face 'bold))
  (narrow-to-region 2 (1- (point-max)))
  (let ((text (buffer-substring (point-min) (point-max)))
        (case-fold-search nil))
    (dolist (re '("\\(ab+\\)c" "日\\|b" "[^[:digit:]]" "日本 \\(a[bc]+\\)!"
                  "[a-z]\\{2,4\\}!" "[^!]\\{6\\}!\\" "end$" "\\(ab+\\)c"))
      (prin1 (condition-case err
                 (list re (string-match re text) (match-data t))
               (error (list re (car err)))))
      (terpri)))
  (terpri))
