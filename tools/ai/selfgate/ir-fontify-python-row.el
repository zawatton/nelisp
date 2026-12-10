;;; ir-fontify-python-row.el --- Fontify five spaced Python chunks -*- lexical-binding: t; -*-
(load (expand-file-name "syntax-entry-fixtures.el" (file-name-directory load-file-name)) nil t t)

(defun selfgate-fontify-python (n)
  (require 'python)
  (require 'font-lock)
  (setq selfgate-syntax-entry-text (selfgate-syntax-entry-python-classes))
  (selfgate-syntax-entry-run
   n '(with-temp-buffer
        (python-mode)
        (insert selfgate-syntax-entry-text)
        (font-lock-set-defaults)
        (let ((chunk-size 180))
          (dotimes (i 5)
            (let ((start (+ (point-min)
                            (/ (* i (- (buffer-size) chunk-size)) 4))))
              (font-lock-fontify-region start (+ start chunk-size)))))
        0)))
