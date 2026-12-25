;;; ir-jpt-row.el --- Five adjacent JIT-lock chunks -*- lexical-binding: t; -*-

(defun selfgate-jpt (n)
  (require 'jit-lock)
  (with-temp-buffer
    (insert (apply #'concat (make-list 500 "日本語の文章と英字 sample です。\n")))
    (text-mode)
    (let ((noninteractive nil))
      (font-lock-set-defaults)
      (jit-lock-register #'font-lock-fontify-region))
    (dotimes (_ n)
      (font-lock-flush 1 7501)
      (dotimes (i 5)
        (jit-lock-fontify-now (1+ (* i 1500)) (+ 1501 (* i 1500))))
      (unless (get-text-property 7500 'fontified)
        (error "Incomplete JIT-lock run")))
    (princ "IR-ROW-COMPLETE\n")))
