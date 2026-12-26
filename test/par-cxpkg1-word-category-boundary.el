;;; -*- lexical-binding: t; -*-
(let ((word-separating-categories '((?k . ?r)))
      (word-combining-categories '((?k . ?r) (?r . ?k))))
  (with-temp-buffer
    (insert "abcdｶﾀｶﾅ")
    (goto-char (point-max))
    (forward-word -1)
    (prin1 (buffer-substring (point) (point-max)))
    (terpri)))
