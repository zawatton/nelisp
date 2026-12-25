;;; par-buffer-hash.el --- buffer-hash of multibyte and unibyte text  -*- lexical-binding: t; -*-
(dolist (txt (list "" "abc" "caf\u00e9" "日本語" (string-to-multibyte "ab\u00e9") (string-to-unibyte "abc") "\x80\xff"))
  (with-temp-buffer
    (insert txt)
    (princ (format "%S %S %S\n" txt enable-multibyte-characters (buffer-hash)))))
(with-temp-buffer
  (insert "日本語")
  (princ (format "%S\n" (list (buffer-hash (current-buffer)) (buffer-hash (buffer-name)) (secure-hash 'sha1 (current-buffer))
    (progn (narrow-to-region 1 2) (buffer-hash))))))
(with-temp-buffer
  (set-buffer-multibyte nil)
  (insert "abc\300")
  (princ (format "%S\n" (buffer-hash))))
(princ (format "%S\n" (condition-case e (buffer-hash 5) (error (car e)))))
;;; par-buffer-hash.el ends here

;; The match data of the caller survive.
(string-match "b\\(c\\)" "abc")
(with-temp-buffer (insert "é漢") (buffer-hash))
(prin1 (list 'match-data (match-data)))
(terpri)
