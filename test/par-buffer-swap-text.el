;;; -*- lexical-binding: t -*-
;; `buffer-swap-text' moves the text with its multibyteness, point and
;; narrowing, but leaves the buffer-local variables.
(dolist (multi '((t t) (t nil) (nil t) (nil nil)))
  (let ((a (generate-new-buffer "swap-a"))
        (b (generate-new-buffer "swap-b")))
    (with-current-buffer a
      (set-buffer-multibyte (car multi))
      (insert (if (car multi) "héllo world" "h\351llo world"))
      (narrow-to-region 2 6)
      (goto-char 3)
      (setq-local fill-column 11))
    (with-current-buffer b
      (set-buffer-multibyte (cadr multi))
      (insert (if (cadr multi) "αβγ" "\377ab"))
      (goto-char 2))
    (prin1 (with-current-buffer a (buffer-swap-text b)))
    (terpri)
    (dolist (buffer (list a b))
      (with-current-buffer buffer
        (prin1 (list enable-multibyte-characters fill-column (point)
                     (point-min) (point-max) (buffer-size)
                     (mapcar #'identity (save-restriction
                                          (widen) (buffer-string)))))
        (terpri)))
    (kill-buffer a)
    (kill-buffer b)))
