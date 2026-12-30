;;; par-cxnet1-header.el --- GNU URL request header validation -*- lexical-binding: t; -*-
(require 'url)
(setq url-proxy-services nil)
(defvar par-cxnet1-header--request nil)

(defun par-cxnet1-header--filter (proc bytes)
  (let ((all (concat (or (process-get proc :request) "") bytes)))
    (process-put proc :request all)
    (when (string-search "\r\n\r\n" all)
      (setq par-cxnet1-header--request all)
      (process-send-string
       proc "HTTP/1.1 200 OK\r\nContent-Length: 2\r\nConnection: close\r\n\r\nok")
      (delete-process proc))))

(let ((server (make-network-process :name "cxnet1-header" :server t
                                    :host 'local :family 'ipv4 :service t
                                    :coding 'binary :filter #'par-cxnet1-header--filter)))
  (unwind-protect
      (let* ((url-request-extra-headers
              (list (cons "X-Cx-Test"
                          (concat "ok" (string 13 10) "X-Injected: yes"))))
             (buffer (condition-case nil
                         (url-retrieve-synchronously
                          (format "http://127.0.0.1:%d/" (process-contact server :service))
                          t t 5)
                       (error nil)))
             (injected (and par-cxnet1-header--request
                            (string-match-p "X-Injected: yes"
                                            par-cxnet1-header--request))))
        (when (buffer-live-p buffer) (kill-buffer buffer))
        (prin1 (list (and (bufferp buffer) t) (and injected t)))
        (terpri))
    (delete-process server)))
