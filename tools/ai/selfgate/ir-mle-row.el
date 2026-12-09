;;; ir-mle-row.el --- Major-mode entry workload -*- lexical-binding: t; -*-

(defun selfgate-mle (n)
  "Enter Emacs Lisp mode N times in fresh temporary buffers."
  (let ((step (byte-compile
               '(lambda () (with-temp-buffer (emacs-lisp-mode) (buffer-size))))))
    (dotimes (_ 8) (funcall step))
    (dotimes (_ n)
      (setq selfgate-sink (funcall step)))
    (when (and (> n 0) (not (eql selfgate-sink 0)))
      (error "Unexpected Emacs Lisp buffer size"))))
