;;; -*- lexical-binding: t; -*-
(defun bep3-row (name thunk)
  (princ (format "%s %S\n" name
                 (condition-case e (funcall thunk)
                   (error (list 'ERR (car e) (cdr e)))))))
(bep3-row "empty" (lambda () (with-temp-buffer (list (bolp) (eolp)))))
(bep3-row "short boundaries" (lambda ()
  (with-temp-buffer
    (insert "a\nb")
    (goto-char 1) (let ((a (list (bolp) (eolp))))
      (goto-char 2) (let ((b (list (bolp) (eolp))))
        (goto-char 3) (let ((c (list (bolp) (eolp))))
          (goto-char 4) (list a b c (list (bolp) (eolp)))))))))
(bep3-row "long ascii" (lambda ()
  (with-temp-buffer
    (insert (make-string 4096 ?a))
    (goto-char 1) (let ((a (list (bolp) (eolp))))
      (goto-char (point-max)) (list a (bolp) (eolp))))))
(bep3-row "multibyte" (lambda ()
  (with-temp-buffer
    (insert "é🙂\nx")
    (goto-char 1) (let ((a (list (bolp) (eolp))))
      (goto-char 4) (list a (bolp) (eolp))))))
(bep3-row "narrow" (lambda ()
  (with-temp-buffer
    (insert "x\na\nz") (narrow-to-region 3 5)
    (goto-char (point-min)) (let ((a (list (bolp) (eolp))))
      (goto-char (point-max)) (list a (bolp) (eolp))))))
(bep3-row "bolp arity" (lambda () (condition-case e (bolp 1) (error (car e)))))
(bep3-row "eolp arity" (lambda () (condition-case e (eolp 1) (error (car e)))))
