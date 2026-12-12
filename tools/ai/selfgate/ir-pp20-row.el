;;; ir-pp20-row.el --- Cold syntax states across subr.el -*- lexical-binding: t; -*-

(defun selfgate-pp20 (n)
  (with-temp-buffer
    (insert-file-contents "vendor/emacs-lisp/subr.el")
    (emacs-lisp-mode)
    (dotimes (_ n)
      (syntax-ppss-flush-cache 1)
      (dotimes (i 20)
        (unless (integerp (car (syntax-ppss (1+ (/ (* (1+ i) (buffer-size)) 20)))))
          (error "Missing syntax state"))))
    (princ "IR-ROW-COMPLETE\n")))
