;;; par-case-convert.el --- Case conversion shapes and errors -*- lexical-binding: t; -*-

(defun par-case-convert-report (label function argument)
  (prin1 (list label (condition-case err (funcall function argument)
                       (error err))))
  (terpri))

(dolist (spec
         `((up-short upcase "hello")
           (up-long upcase ,(make-string 128 ?a))
           (up-multibyte upcase "ößς")
           (down-short downcase "HELLO")
           (down-long downcase ,(make-string 128 ?A))
           (down-multibyte downcase "ÖẞΣ")
           (cap-short capitalize "hello world")
           (cap-long capitalize ,(make-string 128 ?a))
           (cap-multibyte capitalize "ößς")
           (up-empty upcase "")
           (down-error downcase (bad))
           (up-error upcase (bad))
           (cap-error capitalize (bad))))
  (par-case-convert-report (car spec) (nth 1 spec) (nth 2 spec)))

(with-temp-buffer
  (let* ((table (copy-case-table (standard-case-table)))
         (up (copy-sequence (char-table-extra-slot table 0))))
    (set-char-table-range up ?q ?Ö)
    (set-char-table-extra-slot table 0 up)
    (set-case-table table)
    (par-case-convert-report 'custom-up #'upcase "q")
    (par-case-convert-report 'custom-down #'downcase "Q")))
