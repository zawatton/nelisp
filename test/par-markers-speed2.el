;;; par-markers-speed2.el --- marker position and copying -*- lexical-binding: t; -*-
(defun mk2-row (name thunk) (princ (format "%s %S\n" name (condition-case e (funcall thunk) (error (list 'ERR (car e) (cdr e)))))))
(mk2-row "short ascii" (lambda () (with-temp-buffer (insert "abcd") (let ((m (make-marker))) (set-marker m 3) (list (marker-position m) (marker-buffer m) (marker-insertion-type m))))))
(mk2-row "long ascii" (lambda () (with-temp-buffer (insert (make-string 2048 ?a)) (let* ((m (copy-marker 1025 t)) (n (copy-marker m))) (list (marker-position m) (marker-insertion-type m) (marker-position n))))))
(mk2-row "multibyte" (lambda () (with-temp-buffer (insert "é🙂x") (let ((m (copy-marker 3))) (list (marker-position m) (set-marker m (point-max)) (marker-position m))))))
(mk2-row "unset marker" (lambda () (let ((m (make-marker))) (list (marker-position m) (set-marker m nil) (marker-buffer m)))))
(mk2-row "type error" (lambda () (set-marker 3 1)))
