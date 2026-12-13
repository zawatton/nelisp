;;; ir-tpo-row.el --- occur text-property row -*- lexical-binding: t; -*-

(defun selfgate-tpo (n)
  "Run Occur over a deterministic buffer with 200 matches N times."
  (with-temp-buffer
    (let ((source (current-buffer)) result)
      (dotimes (i 2000)
        (insert (if (= (% i 10) 0)
                    (format "line-%04d needle target\n" i)
                  (format "line-%04d ordinary text\n" i))))
      (dotimes (_ n)
        (occur "needle")
        (setq result (get-buffer "*Occur*")))
      (when (> n 0)
        (unless (and (buffer-live-p result)
                     (= (with-current-buffer result (count-lines (point-min) (point-max))) 201))
          (error "Occur did not return the expected 200 matching lines")))
      (when (buffer-live-p result) (kill-buffer result))
      (when (buffer-live-p source) (set-buffer source))
      (princ "IR-ROW-COMPLETE\n"))))
