;;; par-overlay-replace-match.el --- overlay hooks of replace-match -*- lexical-binding: t -*-

;;; Code:

(with-temp-buffer
  (insert "1234")
  (let ((o (make-overlay 2 4)) log)
    (dolist (p '(insert-in-front-hooks modification-hooks insert-behind-hooks))
      (overlay-put o p (list (lambda (ov &rest a) (push (cons p a) log) ))))
    (goto-char 2) (insert "x")
    (prin1 (mapcar (lambda (e) (cons (car e) (cdr e))) (reverse log))) (terpri)
    (setq log nil)
    (goto-char 1) (search-forward "3") (replace-match "x")
    (prin1 (reverse log)) (terpri)))
(with-temp-buffer
  (insert "1234")
  (let* ((o (make-overlay 2 4)) log)
    (overlay-put o 'modification-hooks
                 (list (lambda (_ &rest a) (push (cons inhibit-modification-hooks a) log))))
    (dolist (text '("12" "23" "34" "4" "x1"))
      (erase-buffer) (insert "1234x1") (move-overlay o 2 4) (setq log nil)
      (goto-char 1) (search-forward text) (replace-match "yy")
      (prin1 (list text (reverse log) (buffer-string) (point) (match-end 0)))
      (terpri))))

;;; par-overlay-replace-match.el ends here
