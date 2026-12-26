;;; -*- lexical-binding: t; -*-
(let* ((encoded (with-temp-buffer
                  (insert "hello")
                  (base64-encode-region (point-min) (point-max))
                  (buffer-string)))
       (decoded (with-temp-buffer
                  (insert encoded)
                  (base64-decode-region (point-min) (point-max))
                  (buffer-string)))
       (url-encoded (with-temp-buffer
                      (insert "hello")
                      (base64url-encode-region (point-min) (point-max))
                      (buffer-string)))
       (empty-encode (with-temp-buffer (base64-encode-region 1 1)))
       (empty-decode (with-temp-buffer (base64-decode-region 1 1)))
       (empty-url (with-temp-buffer (base64url-encode-region 1 1))))
  (prin1 (list encoded decoded url-encoded empty-encode empty-decode empty-url
               (condition-case e (base64-encode-region nil 2) (error (cons 'error e)))
               (condition-case e (base64-decode-region nil 2) (error (cons 'error e)))
               (condition-case e (base64url-encode-region nil 2) (error (cons 'error e)))))
  (terpri))
