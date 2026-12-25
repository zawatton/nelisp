;;; ir-ucl-row.el --- Uncomment 1000 Lisp lines -*- lexical-binding: t; -*-

(defun selfgate-ucl (n)
  (require 'newcomment)
  (with-temp-buffer
    (let ((text (apply #'concat (make-list 1000 ";; (message \"sample\")\n"))))
      (insert text)
      (emacs-lisp-mode)
      (dotimes (i n)
        (when (> i 0) (erase-buffer) (insert text))
        (uncomment-region 1 (point-max))
        (unless (= (buffer-size) (- (length text) 3000))
          (error "Incomplete uncomment"))))
    (princ "IR-ROW-COMPLETE\n")))
