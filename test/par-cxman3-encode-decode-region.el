;;; -*- lexical-binding: t; -*-
(with-temp-buffer
  (insert "plain")
  (let ((encoded-length (encode-coding-region (point-min) (point-max) 'utf-8-unix))
        (empty-encoded (encode-coding-region (point-max) (point-max) 'utf-8-unix)))
    (let ((bytes (buffer-string)))
      (let ((decoded-length (decode-coding-region (point-min) (point-max) 'utf-8-unix))
            (empty-decoded (decode-coding-region (point-max) (point-max) 'utf-8-unix)))
        (prin1 (list encoded-length bytes decoded-length (buffer-string) empty-encoded empty-decoded
                     (condition-case e (encode-coding-region 1 2 'bad-coding) (error (cons 'error e)))
                     (condition-case e (decode-coding-region 1 2 'bad-coding) (error (cons 'error e)))))
        (terpri)))))
