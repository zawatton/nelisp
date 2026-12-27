;;; par-bolp-eolp-speed2.el --- boundary predicates and errors -*- lexical-binding: t; -*-
(defun bep2-row (name thunk)
  (princ (format "%s %S\n" name (condition-case e (funcall thunk) (error (list 'ERR (car e) (cdr e)))))))
(bep2-row "short" (lambda () (with-temp-buffer (insert "ab\ncd") (goto-char 1) (list (bolp) (eolp)))))
(bep2-row "long" (lambda () (with-temp-buffer (insert (make-string 4096 ?a)) (goto-char 1) (let ((a (bolp))) (goto-char (point-max)) (list a (eolp))))))
(bep2-row "multibyte" (lambda () (with-temp-buffer (insert "é🙂\nx") (goto-char 3) (list (bolp) (eolp)))))
(bep2-row "invalid positions" (lambda () (with-temp-buffer (insert "abc") (list (goto-char 0) (bolp) (goto-char 999) (eolp)))))

