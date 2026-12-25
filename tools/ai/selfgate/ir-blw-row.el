;;; ir-blw-row.el --- Selfgate buffer-local write row -*- lexical-binding: t; -*-
(defvar-local selfgate-blw-value 1)

(defun selfgate-blw (n)
  (unless (and (integerp n) (>= n 0)) (error "Invalid blw count"))
  (with-temp-buffer
    (setq-local selfgate-blw-value 0)
    (let ((loop (byte-compile
                 '(lambda (count)
                    (let ((r 0))
                      (dotimes (i count)
                        (setq r (setq selfgate-blw-value (1+ i))))
                      r)))))
      (unless (byte-code-function-p loop) (error "blw loop did not compile"))
      (funcall loop 1)
      (setq-local selfgate-blw-value 0)
      (let ((r (funcall loop n)))
        (unless (and (= r n) (= selfgate-blw-value n))
          (error "blw store check failed"))))
    (princ "IR-ROW-COMPLETE\n")))
