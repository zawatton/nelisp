;;; ir-maw2-row.el --- Count the current obarray -*- lexical-binding: t; -*-

(defvar selfgate-sink)

(defun selfgate-maw2 (iterations)
  (let ((step (byte-compile
               (lambda ()
                 (let ((n 0))
                   (mapatoms (lambda (_symbol) (setq n (1+ n)))))
                 0))))
    (unless (byte-code-function-p step)
      (error "Expected a byte-compiled mapatoms step"))
    (dotimes (_ iterations)
      (setq selfgate-sink (funcall step)))
    (princ "IR-ROW-COMPLETE\n")))
