;;; par-cxnet1-keepalive.el --- HTTP connection reuse and idle close -*- lexical-binding: t; -*-
(require 'url)
(setq url-proxy-services nil)
(defvar par-cxnet1-keepalive--connections 0)

(defun par-cxnet1-keepalive--filter (proc bytes)
  (unless (process-get proc :counted)
    (process-put proc :counted t)
    (setq par-cxnet1-keepalive--connections
          (1+ par-cxnet1-keepalive--connections)))
  (let* ((all (concat (or (process-get proc :request) "") bytes))
         (end (string-search "\r\n\r\n" all)))
    (process-put proc :request all)
    (when end
      (let* ((line (car (split-string all "\r\n")))
             (close (string-match-p " /close " line)))
        (process-put proc :request "")
        (process-send-string
         proc (concat "HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\n"
                      "Content-Length: 2\r\nConnection: "
                      (if close "close" "keep-alive") "\r\n\r\nok"))
        (when close (delete-process proc))))))

(defun par-cxnet1-keepalive--get (server path)
  (let ((buffer (url-retrieve-synchronously
                 (format "http://127.0.0.1:%d%s"
                         (process-contact server :service) path) t t 10)))
    (prog1 (and (bufferp buffer) t)
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(let ((server (make-network-process :name "cxnet1-keepalive" :server t
                                    :host 'local :family 'ipv4 :service t
                                    :coding 'binary
                                    :filter #'par-cxnet1-keepalive--filter)))
  (unwind-protect
      (let ((first nil) (second nil))
        (dotimes (_ 100) (setq first (par-cxnet1-keepalive--get server "/keep")))
        (let ((before-close par-cxnet1-keepalive--connections))
          (par-cxnet1-keepalive--get server "/close")
          (accept-process-output nil 0.05)
          (setq second (par-cxnet1-keepalive--get server "/keep"))
          (prin1 (list first before-close second par-cxnet1-keepalive--connections))
          (terpri)))
    (delete-process server)))
