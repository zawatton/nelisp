;;; ir-blr-row.el --- Selfgate buffer-local read row -*- lexical-binding: t; -*-
(defvar-local selfgate-blr-value 1)

(defun selfgate-blr (n)
  (unless (and (integerp n) (>= n 0)) (error "Invalid blr count"))
  (with-temp-buffer
    (setq-local selfgate-blr-value 7)
    (let ((loop (byte-compile
                 '(lambda (count)
                    (let ((r nil))
                      (dotimes (_ count) (setq r selfgate-blr-value))
                      r)))))
      (unless (byte-code-function-p loop) (error "blr loop did not compile"))
      (funcall loop 1)
      (setq-local selfgate-blr-value 7)
      (let ((r (funcall loop n)))
        (when (> n 0)
          (unless (and (= r 7) (= selfgate-blr-value 7))
            (error "blr read check failed")))))
    (princ "IR-ROW-COMPLETE\n")))
