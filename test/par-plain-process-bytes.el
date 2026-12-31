;;; par-plain-process-bytes.el --- Pipe coding across reads -*- lexical-binding: t; -*-
(defun par-plain-process-bytes-wait (p predicate)
  (let ((tries 0))
    (while (and (< tries 50) (not (funcall predicate)))
      (accept-process-output p 0.1)
      (setq tries (1+ tries)))))

(dolist (coding '(binary no-conversion raw-text utf-8))
  (let* ((chunks nil)
         (p (make-process :name "bytes" :command '("cat")
                          :connection-type 'pipe :coding coding
                          :sentinel #'ignore
                          :filter (lambda (_ s) (push s chunks)))))
    (unwind-protect
        (progn
          (process-send-string p (unibyte-string 195))
          (accept-process-output p 0.2)
          (prin1 (list coding 'first (mapcar (lambda (s) (append s nil)) chunks)))
          (terpri)
          (process-send-string p (unibyte-string 169 255 10))
          (par-plain-process-bytes-wait
           p (lambda () (and chunks (memq 10 (append (car chunks) nil)))))
          (let ((result (apply #'concat (nreverse chunks))))
            (prin1 (list coding (multibyte-string-p result) (append result nil)))
            (terpri)))
      (delete-process p))))

(dolist (coding '(binary no-conversion raw-text))
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (let ((p (make-process :name "buffer-bytes" :command '("cat")
                           :connection-type 'pipe :coding coding
                           :sentinel #'ignore :buffer (current-buffer))))
      (unwind-protect
          (progn
            (process-send-string p (unibyte-string 178 195 169 255 10))
            (par-plain-process-bytes-wait p (lambda () (= (buffer-size) 5)))
            (prin1 (list coding (multibyte-string-p (buffer-string))
                         (append (buffer-string) nil)))
            (terpri))
        (delete-process p)))))
