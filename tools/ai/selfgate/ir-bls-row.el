;;; ir-bls-row.el --- so-long's line-statistics workload -*- lexical-binding: t; -*-

(defun selfgate-bls (n)
  "Compute line statistics for the vendored GNU simple.el N times."
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name "vendor/emacs-lisp/simple.el" (getenv "NELISP_HOME")))
    (pcf-ir-request 0)
    (dotimes (_ n)
      (setq selfgate-sink (buffer-line-statistics)))
    (pcf-ir-request 1)
    (when (> n 0)
      ;; Check the fixture and the result independently of the implementation.
      (goto-char (point-min))
      (let ((count 0) (longest 0) (bytes 0))
        (while (< (point) (point-max))
          (let* ((start (point))
                 (end (line-end-position))
                 (size (string-bytes (buffer-substring-no-properties start end))))
            (setq count (1+ count) longest (max longest size) bytes (+ bytes size))
            (forward-line 1)))
        (unless (and (> count 10000)
                     (= (car selfgate-sink) count)
                     (= (nth 1 selfgate-sink) longest)
                     (< (abs (- (nth 2 selfgate-sink) (/ (float bytes) count))) 0.000001))
          (error "Unexpected simple.el line statistics: %S" selfgate-sink)))))
  (princ "IR-ROW-COMPLETE\n"))
