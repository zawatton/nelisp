;;; ir-buffer-substring-ascii-row.el --- ASCII buffer substring workload -*- lexical-binding: t; -*-

(defun selfgate-buffer-substring-ascii (n)
  "Copy 120 ASCII characters without text properties N times."
  (with-temp-buffer
    (let ((expected (make-string 120 ?x)))
      (insert "left" expected "right")
      (put-text-property 5 125 'face 'bold)
      (pcf-ir-request 0)
      (dotimes (_ n)
        (setq selfgate-sink (buffer-substring-no-properties 5 125)))
      (pcf-ir-request 1)
      (when (> n 0)
        (unless (equal-including-properties selfgate-sink expected)
          (error "Unexpected buffer-substring-no-properties result")))))
  (princ "IR-ROW-COMPLETE\n"))
