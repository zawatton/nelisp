;;; -*- lexical-binding: t; -*-
(let* ((accepted (with-temp-buffer
                   (let ((handle (prepare-change-group)))
                     (activate-change-group handle)
                     (insert "x")
                     (accept-change-group handle)
                     (buffer-string))))
       (cancelled (with-temp-buffer
                    (insert "base")
                    (let ((handle (prepare-change-group)))
                      (activate-change-group handle)
                      (insert "discard")
                      (cancel-change-group handle)
                      (buffer-string))))
       (empty (with-temp-buffer (accept-change-group (prepare-change-group)))))
  (prin1 (list accepted cancelled empty
               (condition-case e (prepare-change-group "bad") (error (cons 'error e)))
               (condition-case e (activate-change-group "bad") (error (cons 'error e)))
               (condition-case e (accept-change-group "bad") (error (cons 'error e)))
               (condition-case e (cancel-change-group "bad") (error (cons 'error e)))))
  (terpri))
