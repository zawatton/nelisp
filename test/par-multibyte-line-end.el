;;; par-multibyte-line-end.el --- Forward newline scan bounds and locality -*- lexical-binding: t; -*-

(with-temp-buffer
  (insert "日\n本字\n語")
  ;; Move the gap into a line without changing the surrounding newlines.
  (goto-char 4)
  (insert "🗻")
  (goto-char 3)
  (prin1 (list (line-end-position) (forward-line 1) (point)
               (line-end-position) (forward-line 1) (point)
               (forward-line 1)))
  (terpri)
  (save-restriction
    (narrow-to-region 3 5)
    (goto-char 3)
    (prin1 (list (line-end-position) (pos-eol) (forward-line 1) (point)
                 (forward-line 1)))
    (terpri)))

(defun par-multibyte-line-end-time (position)
  (goto-char position)
  (line-end-position)
  (let ((best 1.0))
    (dotimes (_ 3)
      (let ((start (current-time)))
        (dotimes (_ 512) (line-end-position))
        (setq best (min best (float-time (time-subtract (current-time) start))))))
    best))

(with-temp-buffer
  (insert (apply #'concat (make-list 80000 "日記です\n")))
  ;; Both lookups scan four characters. The one far from the buffer end
  ;; must not repeatedly walk there to recover the byte position of point.
  (let ((middle (par-multibyte-line-end-time 200001))
        (near-end (par-multibyte-line-end-time 399991)))
    (prin1 (list 'local-line-end (< middle (* 8 near-end))))
    (terpri)))
