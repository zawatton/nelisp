;;; par-cxnet1-response.el --- final HTTP response semantics -*- lexical-binding: t; -*-
(require 'url)
(require 'url-http)
(setq url-proxy-services nil)
(defvar par-cxnet1-response--request nil)

(defun par-cxnet1-response--filter (proc bytes)
  (let ((all (concat (or (process-get proc :request) "") bytes)))
    (process-put proc :request all)
    (when (string-search "\r\n\r\n" all)
      (setq par-cxnet1-response--request all)
      (let ((path (cadr (split-string (car (split-string all "\r\n")) " "))))
        (if (equal path "/start")
            (process-send-string
             proc (concat "HTTP/1.1 302 Found\r\nLocation: /done\r\n"
                          "Content-Length: 0\r\nConnection: close\r\n\r\n"))
          (process-send-string
           proc "HTTP/1.1 202 Accepted\r\nX-CaSe: yes\r\nContent-Length: 2\r\nConnection: close\r\n\r\nok"))
        (delete-process proc)))))

(let ((server (make-network-process :name "cxnet1-response" :server t
                                    :host 'local :family 'ipv4 :service t
                                    :coding 'binary
                                    :filter #'par-cxnet1-response--filter)))
  (unwind-protect
      (let* ((url-request-extra-headers '(("X-Cx-Test" . "yes")))
             (buffer (url-retrieve-synchronously
                      (format "http://127.0.0.1:%d/start"
                              (process-contact server :service)) t t 15))
             (result
              (and (bufferp buffer)
                   (with-current-buffer buffer
                     (goto-char (point-min))
                     (let ((status url-http-response-status)
                           (case-fold-search t)
                           (header (re-search-forward "^x-case: yes$" nil t)))
                       (goto-char (point-min))
                       (search-forward "\n\n" nil t)
                       (list status (and header t)
                             (equal (buffer-substring (point) (point-max)) "ok"))))))
             (sent (and par-cxnet1-response--request
                        (string-match-p "X-Cx-Test: yes" par-cxnet1-response--request))))
        (when (buffer-live-p buffer) (kill-buffer buffer))
        (prin1 (list result (and sent t)))
        (terpri))
    (delete-process server)))
