;;; par-net3-long.el --- a long-running client: proxy, drops, uploads -*- lexical-binding: t; -*-

;; Loopback only; fixtures/par-net3-https-server.py provides the servers, a
;; proxy and a relay whose "relay-mode" file delays, drops or refuses.

(load (expand-file-name "fixtures/par-net3-client.el"
                        (file-name-directory load-file-name))
      nil t)

(defun par-n3--mode (mode)
  (write-region mode nil (expand-file-name "relay-mode" par-n3--dir)
                nil 'silent))

(defun par-n3--port (name) (cdr (assoc name par-n3--ports)))

(defun par-n3--wait (seconds test)
  "Wait until TEST returns non-nil, at most SECONDS; return its value."
  (let ((end (+ (float-time) seconds)) value)
    (while (and (not (setq value (funcall test))) (< (float-time) end))
      (accept-process-output nil 0.02))
    value))

(defun par-n3--reply (buffer)
  "Return the status line and the body in BUFFER, and kill it."
  (if (not (buffer-live-p buffer))
      'no-buffer
    (prog1 (with-current-buffer buffer
             (goto-char (point-min))
             (list (buffer-substring (point) (line-end-position))
                   (if (re-search-forward "^\r?\n" nil t)
                       (buffer-substring-no-properties (point) (point-max))
                     'no-body)))
      (kill-buffer buffer))))

(defun par-n3--sync-reply (url &optional proxies)
  (let ((url-proxy-services proxies))
    (par-n3--reply (url-retrieve-synchronously url t t 20))))

(defun par-n3--digest (reply)
  "Replace a large body in REPLY by its length and digest."
  (let ((body (cadr reply)))
    (if (and (stringp body) (> (length body) 100))
        (list (car reply) (length body) (secure-hash 'sha1 body))
      reply)))

(defun par-n3--connect (name)
  "Open a TLS connection to the server NAME; collect what it says."
  (let* ((process (make-network-process
                   :name name :host "localhost" :service (par-n3--port name)
                   :nowait t :coding 'binary
                   :tls-parameters
                   (cons 'gnutls-x509pki
                         (gnutls-boot-parameters :type 'gnutls-x509pki
                                                 :hostname "localhost")))))
    (set-process-filter process
                        (lambda (p text)
                          (process-put p 'got (concat (process-get p 'got) text))))
    (set-process-sentinel process #'ignore)
    process))

(defun par-n3--open-p (process)
  (par-n3--wait 10 (lambda () (not (eq (process-status process) 'connect))))
  (eq (process-status process) 'open))

(unwind-protect
    (progn
      (par-n3--start)
      (let ((proxy (format "127.0.0.1:%d" (par-n3--port "proxy"))))
        (par-n3--row 'proxy-http
          (list (par-n3--sync-reply (par-n3--url "/hello" "http")
                                    (list (cons "http" proxy)))
                (par-n3--requests)))
        (par-n3--close-all)
        (par-n3--row 'proxy-connect
          (list (par-n3--sync-reply (par-n3--url "/hello")
                                    (list (cons "https" proxy)))
                (mapcar (lambda (r) (replace-regexp-in-string "\\`[0-9]+ " "" r))
                        (par-n3--requests))))
        (par-n3--close-all)
        (par-n3--row 'proxy-refuses
          (list (par-n3--sync-reply (par-n3--url "/hello" "other")
                                    (list (cons "https" proxy)))
                (par-n3--requests)))
        (par-n3--close-all))
      (par-n3--row 'cancel
        (let* ((called nil)
               (before (length (process-list)))
               (buffer (url-retrieve (par-n3--url "/never")
                                     (lambda (&rest _) (setq called t)) nil t t))
               (process (progn (par-n3--wait 1 (lambda () nil))
                               (get-buffer-process buffer))))
          (set-process-sentinel process #'ignore)
          (delete-process process)
          (kill-buffer buffer)
          (par-n3--wait 0.2 (lambda () nil))
          (list (process-status process) called
                (- (length (process-list)) before))))
      (par-n3--close-all)
      (par-n3--row 'timers-during-handshake
        (let* ((ticks 0) (done nil) (at-open nil)
               (timer (run-at-time 0.05 0.05 (lambda () (setq ticks (1+ ticks)))))
               (url-proxy-services nil))
          (par-n3--mode "delay")
          (url-retrieve (format "https://localhost:%d/hello" (par-n3--port "relay"))
                        (lambda (&rest _)
                          (setq at-open ticks done (par-n3--reply (current-buffer))))
                        nil t t)
          (par-n3--wait 15 (lambda () done))
          (cancel-timer timer)
          (par-n3--mode "pass")
          (list done (> at-open 8))))
      (par-n3--close-all)
      (par-n3--requests)
      (par-n3--row 'upload-pieces
        (let ((process (par-n3--connect "https"))
              (left 20))
          (list (par-n3--open-p process)
                (progn
                  (process-send-string
                   process (concat "POST /size HTTP/1.1\r\nHost: localhost\r\n"
                                   "Transfer-Encoding: chunked\r\n\r\n"))
                  (let ((timer (run-at-time
                                0 0.01
                                (lambda ()
                                  (cond ((> left 0)
                                         (setq left (1- left))
                                         (process-send-string
                                          process
                                          (concat "186a0\r\n" (make-string 100000 ?u)
                                                  "\r\n")))
                                        ((= left 0)
                                         (setq left -1)
                                         (process-send-string process "0\r\n\r\n")))))))
                    (par-n3--wait 20 (lambda () (string-suffix-p
                                                 "2000000\n"
                                                 (or (process-get process 'got) ""))))
                    (cancel-timer timer)
                    (list left (car (split-string (process-get process 'got) "\r\n")))))
                (progn (delete-process process) (length (par-n3--requests))))))
      (par-n3--row 'upload-buffer
        (let ((url-request-method "PUT")
              (url-request-data (make-string 3000000 ?v)))
          (list (par-n3--sync-reply (par-n3--url "/size"))
                (length (par-n3--requests)))))
      (par-n3--close-all)
      (dolist (n '(0 100 200000))
        (par-n3--row (list 'gzip-chunked n)
          (par-n3--digest
           (par-n3--sync-reply (par-n3--url (format "/gzip-chunked?n=%d" n))))))
      (par-n3--close-all)
      (par-n3--requests)
      (par-n3--row 'network-drop
        ;; The reply stops coming and nothing is closed: only a watchdog sees it.
        (let ((process (par-n3--connect "relay"))
              (log nil))
          (push (par-n3--open-p process) log)
          (process-send-string process
                               "GET /slow?n=600 HTTP/1.1\r\nHost: localhost\r\n\r\n")
          (par-n3--wait 0.2 (lambda () nil))
          (par-n3--mode "stall")
          (push (par-n3--wait 1.5 (lambda () (process-get process 'got))) log)
          (push (process-status process) log)
          (delete-process process)
          (par-n3--mode "pass")
          (setq process (par-n3--connect "relay"))
          (push (par-n3--open-p process) log)
          (process-send-string process
                               "GET /hello HTTP/1.1\r\nHost: localhost\r\n\r\n")
          (push (and (par-n3--wait 5 (lambda () (string-suffix-p
                                                 "hello\n"
                                                 (or (process-get process 'got) ""))))
                     t)
                log)
          (delete-process process)
          (nreverse log)))
      (par-n3--requests)
      (par-n3--row 'back-off
        ;; The way is down for three attempts; each waits twice as long.  A
        ;; handshake can fail without any sentinel call, so watch the status.
        (let ((delay 0.05) (attempts nil) (finished nil))
          (par-n3--mode "refuse")
          (while (not finished)
            (let ((process (par-n3--connect "relay")))
              (if (par-n3--open-p process)
                  (setq attempts (cons 'open attempts) finished t)
                (push 'failed attempts)
                (when (= (length attempts) 3) (par-n3--mode "pass"))
                (if (> (length attempts) 6)
                    (setq finished t)
                  (let ((due nil))
                    (run-at-time delay nil (lambda () (setq due t)))
                    (par-n3--wait 10 (lambda () due)))
                  (setq delay (* 2 delay))))
              (delete-process process)))
          (list (reverse attempts) delay)))
      (par-n3--close-all)
      (par-n3--row 'held-poll
        (let ((beats 0))
          (let ((timer (run-at-time 0.5 0.5 (lambda () (setq beats (1+ beats))))))
            (prog1 (list (par-n3--sync-reply (par-n3--url "/slow?n=4000"))
                         (>= beats 4))
              (cancel-timer timer))))))
  (par-n3--stop))

;;; par-net3-long.el ends here
