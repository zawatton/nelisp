;;; ir-princ-buffer-row.el --- Printing into a buffer -*- lexical-binding: t; -*-

(defun selfgate-princ-buffer (n)
  (with-temp-buffer
    (let ((buffer (current-buffer)))
      (dotimes (_ n) (princ 'alpha buffer))
      (unless (= (buffer-size) (* n 5))
        (error "Unexpected princ buffer output"))
      (when (and (> n 0)
                 (not (equal (buffer-substring-no-properties 1 6) "alpha")))
        (error "Unexpected princ buffer content")))
    (princ "IR-ROW-COMPLETE\n")))
