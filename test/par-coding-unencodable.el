;;; par-coding-encodable.el --- unencodable positions -*- lexical-binding: t -*-

;;; Code:

(prin1 (check-coding-systems-region "ab" nil '(utf-8 us-ascii)))
(terpri)
(prin1 (check-coding-systems-region "aé漢b" nil '(utf-8 us-ascii iso-latin-1)))
(terpri)
(with-temp-buffer
  (insert "xéy")
  (prin1 (check-coding-systems-region (point-min) (point-max) '(us-ascii)))
  (terpri))

;;; par-coding-encodable.el ends here
