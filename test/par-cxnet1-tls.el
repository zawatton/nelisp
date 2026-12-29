;;; par-cxnet1-tls.el --- verified local TLS outcomes -*- lexical-binding: t; -*-

(load (expand-file-name "fixtures/par-net3-client.el"
                        (file-name-directory load-file-name)) nil t)

(defun par-cxnet1-tls--attempt (name trustfiles)
  (par-n3--close-all)
  (let ((gnutls-verify-error t)
        (gnutls-trustfiles trustfiles)
        (process-query-on-exit-flag nil))
    (condition-case err
        (let ((proc
               (open-network-stream
                "cxnet1-tls" nil "localhost"
                (cdr (assoc name par-n3--ports))
                :type 'tls :noquery t)))
          (set-process-query-on-exit-flag proc nil)
          (delete-process proc)
          'accepted)
      (error
       (let ((data (car (cdr err))))
         (cond
          ((and (stringp data) (string-match-p "does not match" data))
           '(refused hostname-mismatch))
          ((and (stringp data)
                (string-match "verification code \\([0-9]+\\)" data))
           (list 'refused 'certificate-verification
                 (string-to-number (match-string 1 data))))
          (t (list 'refused 'other-error (car err)
                   (mapcar #'type-of (cdr err))))))))))

(unwind-protect
    (progn
      (par-n3--start)
      (let ((root (expand-file-name "root.pem" par-n3--dir)))
        (let* ((good (par-cxnet1-tls--attempt "https" (list root)))
               (wrong-host (par-cxnet1-tls--attempt "other" (list root)))
               (expired (par-cxnet1-tls--attempt "expired" (list root)))
               (unknown-ca
                (par-cxnet1-tls--attempt
                 "https" (list (expand-file-name "untrusted-root.pem"
                                                par-n3--dir)))))
          (prin1 (list good wrong-host expired unknown-ca))
          (terpri))))
  (par-n3--close-all)
  (par-n3--stop))

;;; par-cxnet1-tls.el ends here
