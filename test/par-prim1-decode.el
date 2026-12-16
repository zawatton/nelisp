;;; -*- lexical-binding: t; -*-
(with-temp-buffer
  (set-buffer-multibyte nil)
  (insert (unibyte-string 120 97 32 230 151 165 230 156 172 232 170 158 121))
  (put-text-property 2 4 'face 'bold)
  (narrow-to-region 2 (1- (point-max)))
  (let ((bytes (buffer-substring-no-properties (point-min) (point-max))))
    (prin1 (mapcar (lambda (coding)
                     (let ((text (decode-coding-string bytes coding)))
                       (list text (length text) (multibyte-string-p text))))
                   '(utf-8 utf-8-unix))))
  (terpri))

(let ((bytes (unibyte-string 99 97 102 233 13 10)))
  (prin1 (mapcar (lambda (coding)
                   (let ((text (decode-coding-string bytes coding)))
                     (list (string-to-list text) (multibyte-string-p text))))
                 '(latin-1 iso-8859-1-unix iso-8859-1-dos)))
  (terpri))
