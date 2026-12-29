;;; par-insert-char-speed3.el --- insert-char corners -*- lexical-binding: t; -*-
(defun ic3-row (name thunk)
  (princ (format "%s %S\n" name
                 (condition-case e (funcall thunk)
                   (error (list 'ERR (car e) (cdr e)))))))
(ic3-row "short ascii" (lambda ()
  (with-temp-buffer
    (insert "ab")
    (let ((result (insert-char ?x)))
      (list result (buffer-string) (point))))))
(ic3-row "long ascii growth" (lambda ()
  (with-temp-buffer
    (insert "p")
    (goto-char 2)
    (let ((result (insert-char ?x 4096)))
      (list result (buffer-size) (point) (char-after 2)
            (char-before (point-max)))))))
(ic3-row "multibyte growth" (lambda ()
  (with-temp-buffer
    (insert-char ?é 4096)
    (list (buffer-size) (string-bytes (buffer-string))
          (char-after 1) (char-before (point-max))))))
(ic3-row "inherit" (lambda ()
  (with-temp-buffer
    (insert "a")
    (put-text-property 1 2 'face 'bold)
    (goto-char 2)
    (insert-char ?b 2 t)
    (list (buffer-string) (get-text-property 2 'face)))))
(ic3-row "zero and negative" (lambda ()
  (with-temp-buffer
    (insert "ab")
    (let ((zero (insert-char ?x 0)) (negative (insert-char ?y -2)))
      (list zero negative (buffer-string) (point))))))
(ic3-row "type error" (lambda () (insert-char "x" 2)))
(ic3-row "count type error" (lambda () (insert-char ?x "2")))

(ic3-row "unibyte truncation" (lambda ()
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-char 233 3)
    (list (buffer-string) (buffer-size) (point))))
)