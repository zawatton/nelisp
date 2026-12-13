;;; ir-cts-row.el --- current-time-string formatting cost -*- lexical-binding: t; -*-

(defvar selfgate-sink)

(defun selfgate-cts (iterations)
  (let ((step (byte-compile (lambda () (current-time-string '(0 0) t)))))
    (unless (byte-code-function-p step)
      (error "Expected a byte-compiled current-time-string caller"))
    (unless (equal (funcall step) "Thu Jan  1 00:00:00 1970")
      (error "Unexpected current-time-string result"))
    (dotimes (_ iterations)
      (setq selfgate-sink (funcall step)))
    (when (and (> iterations 0)
               (not (equal selfgate-sink "Thu Jan  1 00:00:00 1970")))
      (error "Unexpected current-time-string result"))
    (princ "IR-ROW-COMPLETE\n")))
