;;; par-replace-markers.el --- markers around replace-match -*- lexical-binding: t; -*-

(dolist (edit '(("abc" "WXYZ") ("abc" "XYZ") ("abc" "X") ("abc" "") ("\\b" "XY")))
  (with-temp-buffer
    (insert "x abc z")
    (goto-char 2)
    (re-search-forward (car edit))
    (let* ((from (match-beginning 0))
           (to (match-end 0))
           (markers (mapcar
                     (lambda (pos) (list (copy-marker pos) (copy-marker pos t)))
                     (list (1- from) from (min (1+ from) to) to (1+ to)))))
      (replace-match (cadr edit) t t)
      (prin1 (list (buffer-string) (point) (match-beginning 0) (match-end 0)
                   (mapcar (lambda (pair) (mapcar #'marker-position pair)) markers)))
      (terpri))))

(with-temp-buffer
  (insert "a foo b")
  (let ((base (current-buffer))
        (peer (make-indirect-buffer (current-buffer) "replace-peer")))
    (unwind-protect
        (let ((marker (with-current-buffer peer
                        (narrow-to-region 3 8)
                        (goto-char 6)
                        (copy-marker 4 t))))
          (goto-char (point-min))
          (search-forward "foo")
          (replace-match "LONGER" t t)
          (with-current-buffer peer
            (prin1 (list (buffer-string) (point-min) (point-max) (point)
                         (marker-position marker)
                         (eq (buffer-base-buffer) base)))
            (terpri)))
      (kill-buffer peer))))
