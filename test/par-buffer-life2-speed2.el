;;; par-buffer-life2-speed2.el --- buffer lookup and creation -*- lexical-binding: t; -*-
(defun bl3-row (name thunk)
  (princ (format "%s %S\n" name
                 (condition-case e (funcall thunk)
                   (error (list 'ERR (car e) (cdr e)))))))
(bl3-row "short ascii" (lambda ()
  (with-temp-buffer
    (insert "abcd")
    (let ((b (current-buffer)) (name (buffer-name)))
      (list (buffer-size) (eq (get-buffer name) b) (eq (set-buffer b) b))))))
(bl3-row "long ascii" (lambda ()
  (with-temp-buffer
    (insert (make-string 2048 ?a))
    (let ((b (current-buffer)))
      (list (buffer-size) (eq (get-buffer (buffer-name b)) b))))))
(bl3-row "multibyte" (lambda ()
  (with-temp-buffer
    (insert "é🙂x")
    (let ((name (generate-new-buffer-name "*speed2*")))
      (let ((b (generate-new-buffer name)))
        (prog1 (list (buffer-name b) (buffer-size b)) (kill-buffer b)))))))
(bl3-row "temp buffer" (lambda ()
  (with-temp-buffer (insert "temporary") (buffer-size))))
(bl3-row "unknown name" (lambda () (get-buffer "*missing speed2*")))
