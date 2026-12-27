;;; par-restriction-speed2.el --- excursion and restriction behavior -*- lexical-binding: t; -*-
(defun sr2-row (name thunk) (princ (format "%s %S\n" name (condition-case e (funcall thunk) (error (list 'ERR (car e) (cdr e)))))))
(sr2-row "short ascii" (lambda () (with-temp-buffer (insert "abcdefgh") (goto-char 3) (save-excursion (goto-char 7)) (point))))
(sr2-row "long ascii" (lambda () (with-temp-buffer (insert (make-string 2048 ?a)) (save-restriction (narrow-to-region 10 100) (list (point-min) (point-max))) (list (point-min) (point-max)))))
(sr2-row "multibyte" (lambda () (with-temp-buffer (insert "é🙂xyz") (goto-char 3) (save-excursion (goto-char 5)) (save-restriction (narrow-to-region 2 4) (list (point-min) (point-max))) (list (point) (point-min) (point-max)))))
(sr2-row "narrow widening" (lambda () (with-temp-buffer (insert "abcdef") (narrow-to-region 2 5) (list (point-min) (point-max) (buffer-string)))))
(sr2-row "range error" (lambda () (with-temp-buffer (insert "abc") (narrow-to-region 0 9))))
