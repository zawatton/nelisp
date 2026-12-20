;;; par-search-count-zero.el --- search with COUNT 0  -*- lexical-binding: t; -*-
(dolist (dir '(re-search-forward re-search-backward search-forward search-backward))
  (dolist (noerror '(t nil move))
    (with-temp-buffer
      (insert "ab ab ab")
      (goto-char 4)
      (string-match "b" "ab")
      (let ((r (condition-case e (funcall dir (if (memq dir '(re-search-forward re-search-backward)) "a" "a") nil noerror 0) (error (car e)))))
        (princ (format "%s %S %S %S %S\n" dir noerror r (point) (mapcar (lambda (x) (if (markerp x) (list 'marker (marker-buffer x)) x)) (match-data))))))))
;;; par-search-count-zero.el ends here
