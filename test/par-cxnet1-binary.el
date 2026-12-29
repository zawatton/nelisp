;;; par-cxnet1-binary.el --- binary URL bodies over loopback -*- lexical-binding: t; -*-
(require 'url)

(setq url-proxy-services nil)
(defvar par-cxnet1--requests 0)

(defun par-cxnet1--reply (proc body)
  (process-send-string
   proc (concat "HTTP/1.1 200 OK\r\nContent-Length: "
                (number-to-string (string-bytes body))
                "\r\nConnection: close\r\n\r\n" body))
  (delete-process proc))

(defun par-cxnet1--serve (proc request)
  (let* ((end (string-search "\r\n\r\n" request))
         (body (if end (substring request (+ end 4)) "")))
    (setq par-cxnet1--requests (1+ par-cxnet1--requests))
    (par-cxnet1--reply proc body)))

(defun par-cxnet1--filter (proc bytes)
  (let* ((all (concat (or (process-get proc :request) "") bytes))
         (end (string-search "\r\n\r\n" all))
         (need (and (string-match "[Cc]ontent-[Ll]ength: *\\([0-9]+\\)" all)
                    (string-to-number (match-string 1 all)))))
    (process-put proc :request all)
    (when (and end need (>= (- (string-bytes all) end 4) need))
      (par-cxnet1--serve proc all))))

(let ((server (make-network-process :name "cxnet1-binary" :server t
                                    :host 'local :family 'ipv4 :service t
                                    :coding 'binary :filter #'par-cxnet1--filter)))
  (unwind-protect
      (dolist (size '(1 256 8388608))
        (let ((body (make-string size 0)))
          (setq body (string-as-unibyte body))
          (dotimes (i size) (aset body i (logand i 255)))
          (let* ((url-request-method "POST")
                 (url-request-data body)
                 (buffer (url-retrieve-synchronously
                          (format "http://127.0.0.1:%d/echo"
                                  (process-contact server :service)) t t 60))
                 (returned
                  (and (bufferp buffer)
                       (with-current-buffer buffer
                         (goto-char (point-min))
                         (search-forward "\n\n" nil t)
                         (buffer-substring (point) (point-max)))))
                 (ok (and returned (equal body returned))))
            (when (buffer-live-p buffer) (kill-buffer buffer))
            (prin1 (list size (and ok t)))
            (terpri))))
    (delete-process server)))
