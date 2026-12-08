;;; ir-dcr-row.el --- short UTF-8 region decoding benchmark -*- lexical-binding: t; -*-

(defun selfgate-dcr (n)
  "Decode a fixed 55-byte ASCII region as UTF-8 N times."
  (with-temp-buffer
    (insert "  -rw-r--r-- 1 u g 1 Dec  8 20:00 file-001-alpha-cp.txt")
    (let ((end (point-max))
          (step (byte-compile '(lambda (end) (decode-coding-region 1 end 'utf-8)))))
      (dotimes (_ n)
        (setq selfgate-sink (funcall step end)))
      (when (> n 0)
        (unless (and (= selfgate-sink 55) (= (buffer-size) 55))
          (error "Unexpected short coding region result"))))))
