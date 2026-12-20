;;; par-alias-names.el --- names GNU defines as aliases -*- lexical-binding: t; -*-
(defun pan-p (&rest x) (prin1 x) (terpri))
(dolist (s '(beep chmod compare-window-configurations flatten-list indent-to-column mkdir point-at-bol point-at-eol rplaca rplacd
             send-region send-string set-temporary-overlay-map user-original-login-name wholenump))
  (pan-p s (symbol-function s) (functionp (indirect-function s))))
(with-temp-buffer (insert "abc\ndefg\nhi") (goto-char 6) (pan-p (with-no-warnings (point-at-bol)) (with-no-warnings (point-at-eol)))
  (goto-char (point-max)) (indent-to-column 6) (pan-p (buffer-string)))
(let ((c (list 1 2))) (rplaca c 'a) (rplacd c '(b c)) (pan-p c (flatten-list '(1 (2 nil (3)) . 4))))
(let ((d (make-temp-name (expand-file-name "pan" temporary-file-directory)))) (mkdir d) (pan-p (file-directory-p d)) (chmod d #o700) (pan-p (file-modes d)) (delete-directory d))
