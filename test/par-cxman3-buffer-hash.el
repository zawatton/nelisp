;;; -*- lexical-binding: t; -*-
(let ((sha256 (and (memq 'sha256 (secure-hash-algorithms)) t))
      (algorithm-count (> (length (secure-hash-algorithms)) 0))
      (same-hash (with-temp-buffer
                   (insert "content")
                   (let ((hash (buffer-hash)))
                     (equal hash (buffer-hash (current-buffer))))))
      (empty-hash (with-temp-buffer
                    (and (stringp (buffer-hash)) (> (length (buffer-hash)) 0)))))
  (prin1 (list sha256 algorithm-count same-hash empty-hash
               (condition-case e (secure-hash-algorithms t) (error (cons 'error e)))
               (condition-case e (buffer-hash "no-such-buffer") (error (cons 'error e)))))
  (terpri))
