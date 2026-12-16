;;; -*- lexical-binding: t; -*-
(with-temp-buffer
  (insert (propertize "x日a\tb\u0301語\tZ\n末尾" 'face 'bold))
  (narrow-to-region 2 (point-max))
  (let ((tab-width 4))
    (prin1 (mapcar (lambda (position) (goto-char position) (current-column))
                   '(2 3 4 5 7 8 9 10 11)))
    (terpri)
    (goto-char 8)
    (insert "本")
    (prin1 (list (current-column) (point))))
  (terpri))
