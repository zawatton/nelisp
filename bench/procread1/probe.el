;;; probe.el --- Checked process-read timing rows -*- lexical-binding: t; -*-

(setq default-directory (getenv "PROCREAD_FIXTURE"))
(let* ((expected-status
        (with-temp-buffer
          (insert-file-contents-literally (getenv "PROCREAD_STATUS_EXPECTED"))
          (split-string (buffer-string) "\n" t)))
       (payload-path (getenv "PROCREAD_PAYLOAD"))
       (expected-payload
        (with-temp-buffer
          (set-buffer-multibyte nil)
          (insert-file-contents-literally payload-path)
          (buffer-string))))
  (unless (= (length expected-payload) 5000000)
    (error "Payload fixture length mismatch: %d" (length expected-payload)))
  (dolist (row '(prs prc))
    (let ((elapsed 0.0))
      (dotimes (_ (string-to-number (getenv "PROCREAD_TRIPS")))
        (let (result exit-status duration)
          (if (eq row 'prs)
              (let ((started (float-time)))
                (setq result (process-lines "git" "status" "--porcelain=v2")
                      duration (- (float-time) started)))
            (with-temp-buffer
              (let ((started (float-time)))
                (setq exit-status (call-process "cat" nil t nil payload-path)
                      duration (- (float-time) started)))
              (setq result (buffer-string))))
          (setq elapsed (+ elapsed duration))
          (unless (if (eq row 'prs)
                      (equal result expected-status)
                    (and (= exit-status 0)
                         (= (length result) 5000000)
                         (equal result expected-payload)))
            (error "Mismatch in %s result" row))))
      (princ (format "ROW engine=%s sample=%s row=%s trips=%s timed-seconds=%.9f\n"
                     (getenv "PROCREAD_ENGINE") (getenv "PROCREAD_SAMPLE")
                     row (getenv "PROCREAD_TRIPS") elapsed))))
  (princ "PROCREAD-DONE\n"))
