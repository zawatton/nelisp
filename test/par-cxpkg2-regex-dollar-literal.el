;; -*- lexical-binding: t; -*-\n
(let* ((pattern "$\\([0-9]+\\)")
       (string "$0"))
  (if (fboundp 'nelisp-rx-string-match)
      (let* ((match (nelisp-rx-string-match pattern string))
             (group (and match (car (plist-get match :groups)))))
        (prin1 (and match
                    (list (plist-get match :start)
                          (plist-get match :end)
                          (substring string (plist-get group :start)
                                     (plist-get group :end))))))
    (let ((start (string-match pattern string)))
      (prin1 (and start (list start (match-end 0) (match-string 1 string)))))))
(terpri)
