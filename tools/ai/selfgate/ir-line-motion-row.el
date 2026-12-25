;;; ir-line-motion-row.el --- Standalone line motion -*- lexical-binding: t; -*-

(defun selfgate-line-motion (n)
  "Move between two lines and query their boundaries N times."
  (with-temp-buffer
    (insert "alpha\nbeta\n")
    (goto-char 1)
    (forward-line 0)
    (let (remaining start end)
      (pcf-ir-request 0)
      (dotimes (_ n)
        (setq remaining (forward-line 1)
              start (line-beginning-position)
              end (line-end-position))
        (beginning-of-line 0))
      (pcf-ir-request 1)
      (when (> n 0)
        (unless (and (= remaining 0) (= start 7) (= end 11) (= (point) 1))
          (error "Unexpected line motion: %S %S %S %S" remaining start end (point))))))
  (princ "IR-ROW-COMPLETE\n"))
