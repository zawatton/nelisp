;;; par-insert-and-inherit-speed3.el --- inherited insertion corners -*- lexical-binding: t; -*-
(defun ia3-row (name thunk)
  (princ (format "%s %S\n" name
                 (condition-case e (funcall thunk)
                   (error (list 'ERR (car e) (cdr e)))))))
(ia3-row "short ascii" (lambda ()
  (with-temp-buffer
    (insert "ab") (goto-char 2)
    (let ((result (insert-and-inherit "x")))
      (list result (buffer-string) (point))))))
(ia3-row "long ascii" (lambda ()
  (with-temp-buffer
    (insert "a") (goto-char 2)
    (let ((result (insert-and-inherit (make-string 4096 ?x))))
      (list result (buffer-size) (point) (char-before (point-max)))))))
(ia3-row "multibyte" (lambda ()
  (with-temp-buffer
    (let ((result (insert-and-inherit (make-string 4096 ?é))))
      (list result (buffer-size) (string-bytes (buffer-string))
            (char-before (point-max)))))))
(ia3-row "multiple args" (lambda ()
  (with-temp-buffer
    (let ((result (insert-and-inherit ?A "bc" ?é)))
      (list result (buffer-string) (point))))))
(ia3-row "property inheritance" (lambda ()
  (with-temp-buffer
    (insert "a") (put-text-property 1 2 'face 'bold) (goto-char 2)
    (insert-and-inherit "b")
    (list (buffer-string) (get-text-property 2 'face)))))
(ia3-row "no args" (lambda ()
  (with-temp-buffer (insert "a") (list (insert-and-inherit) (buffer-string)))))
(ia3-row "type error" (lambda () (insert-and-inherit '(1 2))))
