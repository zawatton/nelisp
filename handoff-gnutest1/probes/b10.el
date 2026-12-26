;; -*- lexical-binding: t -*-
(defmacro s (&rest b) `(princ (format "%S\n" (condition-case e (progn ,@b) (error (list (car e) (cadr e)))))))
(let ((ct (make-char-table 'x 1)))
 (dolist (f '(reverse nreverse length append vconcat concat safe-length sequencep vectorp arrayp)) (s (cons f (funcall f ct))))
 (s (mapcar #'identity ct)) (s (mapc #'identity ct)) (s (mapcan #'list ct)) (s (mapconcat #'identity ct)) (s (elt ct 5)) (s (aref ct 70000)) (s (length= ct 4194304)) (s (length< ct 4)) (s (length> ct 5)))
