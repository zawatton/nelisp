;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-match-data)
  (let ((native (symbol-function 'make-indirect-buffer)))
    (defalias 'make-indirect-buffer
      (lambda (base name &optional clone inhibit-buffer-hooks)
        (let ((buffer (funcall native base name clone inhibit-buffer-hooks)))
          (when clone
            (let ((base-mark (with-current-buffer base (mark t))))
              (when base-mark
                (with-current-buffer buffer (set-mark base-mark)))))
          buffer)))))
(with-temp-buffer
  (insert "alpha")
  (goto-char (point-min))
  (set-mark (point-max))
  (setq mark-active t)
  (call-interactively 'clone-indirect-buffer)
  (princ (format "point=%S mark=%S\n" (point) (mark t))))
