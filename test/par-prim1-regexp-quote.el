;;; -*- lexical-binding: t; -*-
(with-temp-buffer
  (insert (propertize "x日.a[bc]\\?語z" 'face 'bold))
  (narrow-to-region 2 (1- (point-max)))
  (let* ((text (buffer-substring (point-min) (point-max)))
         (bare (buffer-substring-no-properties (point-min) (point-max)))
         (plain (propertize "日本語" 'face 'italic))
         (re (regexp-quote text)))
    (prin1 (list re (equal re (regexp-quote bare)) (string-match re text)
                 (get-text-property 0 'face re)
                 (eq plain (regexp-quote plain))))
    (terpri)))

(prin1 (mapcar (lambda (text) (string-to-list (regexp-quote text)))
               (list "" ".*+?[^$\\" "plain"
                     (string 0 31 127 128 255 256 #x10ffff)
                     (apply #'string (number-sequence 0 127)))))
(terpri)
