;;; ir-cmw-row.el --- Inspect command status during an obarray walk -*- lexical-binding: t; -*-

(defvar selfgate-sink)

(defun selfgate-cmw (iterations)
  (let ((step (byte-compile
               (lambda ()
                 (let ((n 0))
                   (mapatoms (lambda (symbol)
                               (when (commandp symbol)
                                 (setq n (1+ n))))))
                 0))))
    (unless (byte-code-function-p step)
      (error "Expected a byte-compiled commandp walk step"))
    (dotimes (_ iterations)
      (setq selfgate-sink (funcall step)))
    (princ "IR-ROW-COMPLETE\n")))
