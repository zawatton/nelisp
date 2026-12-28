;;; par-net1-tls-default.el --- TLS without asking for verification -*- lexical-binding: t; -*-

;; Nobody here sets `gnutls-verify-error'.  GNU then still refuses a bad
;; certificate in batch, through the Network Security Manager, both for
;; `open-network-stream' and for url.el.  Loopback only.

(load (expand-file-name "fixtures/par-net3-client.el"
                        (file-name-directory load-file-name)) nil t)
(require 'url)

(defun par-net1-tls--stream (name)
  (par-n3--close-all)
  (condition-case err
      (let ((proc (open-network-stream
                   "net1-tls" nil "localhost" (cdr (assoc name par-n3--ports))
                   :type 'tls :noquery t)))
        (if (not proc)
            'none
          (prog1 (if (process-live-p proc) 'accepted 'closed)
            (delete-process proc))))
    (error (list 'error (car err)))))

(defun par-net1-tls--url (name)
  (par-n3--close-all)
  (condition-case err
      (let ((buffer (url-retrieve-synchronously
                     (format "https://localhost:%d/hello"
                             (cdr (assoc name par-n3--ports)))
                     t t 20)))
        (if (not buffer)
            'none
          (prog1 (with-current-buffer buffer
                   (if (and (boundp 'url-http-response-status)
                            url-http-response-status)
                       url-http-response-status
                     'no-response))
            (kill-buffer buffer))))
    (error (list 'error (car err)))))

(unwind-protect
    (progn
      (par-n3--start)
      (let ((root (expand-file-name "root.pem" par-n3--dir))
            (untrusted (expand-file-name "untrusted-root.pem" par-n3--dir)))
        (dolist (kind (list #'par-net1-tls--stream #'par-net1-tls--url))
          (dolist (case (list (list "https" root) (list "other" root)
                              (list "expired" root) (list "https" untrusted)))
            (let ((gnutls-trustfiles (list (cadr case))))
              (prin1 (list (car case) (equal (cadr case) root)
                           (funcall kind (car case))))
              (terpri))))))
  (par-n3--close-all)
  (par-n3--stop))

;;; par-net1-tls-default.el ends here
