;;; ir-replace-string-in-region-row.el --- literal replacement workload -*- lexical-binding: t; -*-

(defun selfgate-replace-string-in-region (n)
  "Replace 200 literal matches in a buffer forth and back N times."
  (with-temp-buffer
    (let (count)
      (dotimes (_ 200) (insert "some text foo and more text\n"))
      (let ((expected (buffer-string)))
        (pcf-ir-request 0)
        (dotimes (_ n)
          (setq count (replace-string-in-region "foo" "quux" (point-min)))
          (replace-string-in-region "quux" "foo" (point-min)))
        (pcf-ir-request 1)
        (unless (and (or (= n 0) (eql count 200))
                     (equal (buffer-string) expected))
          (error "Unexpected replace-string-in-region result")))))
  (princ "IR-ROW-COMPLETE\n"))
