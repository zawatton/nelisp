;; -*- lexical-binding: t; -*-
(let ((default-directory "/mock::/"))
  (let ((directory (temporary-file-directory)))
    (prin1 (and (stringp directory)
                (string-match-p "\\`/mock:.*:/tmp/?\\'" directory)))))
(terpri)
