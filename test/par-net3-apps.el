;;; par-net3-apps.el --- requests as applications make them -*- lexical-binding: t; -*-

;; A messenger (long polling), a LINE client (server-sent events, JSON), a
;; phone link (a local HTTP server for several clients).  Loopback only; the
;; HTTP servers are Lisp in this process, and the TLS one is
;; fixtures/par-net3-https-server.py.

(load (expand-file-name "fixtures/par-net3-client.el"
                        (file-name-directory load-file-name))
      nil t)

;;; A small HTTP server in Lisp.

(defvar par-n3a--log nil)
(defvar par-n3a--waiting nil "Clients of /poll that wait for an answer.")

(defun par-n3a--reply (proc body &optional kind close)
  (process-send-string
   proc (concat "HTTP/1.1 200 OK\r\nContent-Type: " (or kind "text/plain")
                (if close "\r\nConnection: close" "")
                (format "\r\nContent-Length: %d\r\n\r\n" (string-bytes body))
                body))
  (when close (delete-process proc)))

(defun par-n3a--serve (proc method path body)
  (push (format "%s %s" method path) par-n3a--log)
  (pcase path
    ("/poll" (push proc par-n3a--waiting))
    ("/echo" (par-n3a--reply proc (encode-coding-string
                                   (format "<%s>" (decode-coding-string body 'utf-8))
                                   'utf-8)
                             "text/plain; charset=utf-8"))
    ("/drop" (delete-process proc))
    ("/silent" nil)
    ((pred (string-prefix-p "/id/"))
     (par-n3a--reply proc (concat "you are " (substring path 4))))
    (_ (par-n3a--reply proc "?" nil t))))

(defun par-n3a--server-filter (proc text)
  "Collect TEXT; serve every complete request of PROC, also pipelined ones."
  (let ((all (concat (process-get proc 'rest) text)) (more t))
    (while (and more (string-match "\r\n\r\n" all))
      (let* ((head (substring all 0 (match-beginning 0)))
             (start (match-end 0))
             (length (if (string-match "^Content-length: *\\([0-9]+\\)" head)
                         (string-to-number (match-string 1 head))
                       0))
             (words (split-string (car (split-string head "\r\n")) " ")))
        (if (< (length all) (+ start length))
            (setq more nil)
          (let ((body (substring all start (+ start length))))
            (setq all (substring all (+ start length)))
            (par-n3a--serve proc (car words) (cadr words) body)))))
    (when (process-live-p proc) (process-put proc 'rest all))))

(defvar par-n3a--server
  (let ((case-fold-search t))
    (make-network-process :name "phone-link" :server 20 :service t :host 'local
                          :family 'ipv4 :coding 'binary :noquery t
                          :filter #'par-n3a--server-filter)))

(defun par-n3a--url (path)
  (format "http://127.0.0.1:%d%s" (process-contact par-n3a--server :service) path))

(defun par-n3a--body (buffer)
  (with-current-buffer buffer
    (goto-char (or (and (boundp 'url-http-end-of-headers) url-http-end-of-headers)
                   (point-min)))
    (prog1 (string-trim (buffer-substring (point) (point-max)))
      (let ((kill-buffer-query-functions nil)) (kill-buffer (current-buffer))))))

;;; Server-sent events in a filter.

(defvar par-n3a--events 0)
(defvar par-n3a--event-bytes 0)

(defun par-n3a--event-filter (proc text)
  "Count the events in TEXT without keeping them."
  (let* ((all (concat (process-get proc 'rest) text)) (start 0))
    (while (string-match "\n\n" all start)
      (setq par-n3a--events (1+ par-n3a--events)
            par-n3a--event-bytes (+ par-n3a--event-bytes (- (match-end 0) start))
            start (match-end 0)))
    (process-put proc 'rest (substring all start))))

(defun par-n3a--memory ()
  "Return the resident memory of this Emacs in kB."
  (garbage-collect)
  (with-temp-buffer
    (insert-file-contents-literally "/proc/self/status")
    (re-search-forward "^VmRSS:\\s-*\\([0-9]+\\)")
    (string-to-number (match-string 1))))

(defun par-n3a--stream (name count)
  "Read COUNT events of 1 kB from the server NAME; return how it went."
  (setq par-n3a--events 0 par-n3a--event-bytes 0)
  (let* ((port (cdr (assoc name par-n3--ports)))
         (proc (open-network-stream "events" nil "localhost" port :coding 'binary
                                    :type (if (equal name "http") 'plain 'tls))))
    (set-process-filter proc #'par-n3a--event-filter)
    (set-process-sentinel proc #'ignore)
    (process-send-string proc (format "GET /events?n=%d HTTP/1.1\r\nHost: x\r\n\r\n" count))
    (prog1 (list (par-n3--wait (lambda () (>= par-n3a--events count)) 50)
                 par-n3a--events)
      (delete-process proc))))

(unwind-protect
    (progn
      (par-n3--start)
      ;; Several clients of the Lisp server at once.
      (par-n3--row 'several-clients
        (let ((answers nil))
          (dotimes (i 12)
            (url-retrieve (par-n3a--url (format "/id/%d" i))
                          (lambda (_) (push (par-n3a--body (current-buffer)) answers))
                          nil t t))
          (list (par-n3--wait (lambda () (= (length answers) 12)))
                (sort answers #'string<))))
      (par-n3--row 'pipelined
        (let* ((got "")
               (proc (make-network-process
                      :name "client" :host "127.0.0.1" :coding 'binary
                      :service (process-contact par-n3a--server :service)
                      :filter (lambda (_ text) (setq got (concat got text))))))
          (process-send-string proc "GET /id/a HTTP/1.1\r\n\r\nGET /id/b HTTP/1.1\r\n\r\nGET /i")
          (par-n3--wait (lambda () (string-search "you are b" got)))
          (process-send-string proc "d/c HTTP/1.1\r\n\r\n")
          (prog1 (list (par-n3--wait (lambda () (string-search "you are c" got)))
                       (length (split-string got "HTTP/1.1 200 OK" t)))
            (delete-process proc))))
      (par-n3--row 'utf-8-body
        (let ((url-request-method "POST")
              (url-request-data (encode-coding-string "h\u00e9 \u65e5\u672c" 'utf-8)))
          (let ((buffer (url-retrieve-synchronously (par-n3a--url "/echo") t t 10)))
            (decode-coding-string (par-n3a--body buffer) 'utf-8))))
      ;; Long polling: each answer starts the next request.
      (par-n3--row 'long-polling
        (let* ((got nil) (poll nil))
          (setq par-n3a--log nil)
          (setq poll (lambda ()
                       (url-retrieve (par-n3a--url "/poll")
                                     (lambda (_)
                                       (push (par-n3a--body (current-buffer)) got)
                                       (when (< (length got) 25) (funcall poll)))
                                     nil t t)))
          (funcall poll)
          (dotimes (i 25)
            (par-n3--wait (lambda () par-n3a--waiting))
            (par-n3a--reply (pop par-n3a--waiting) (format "message %d" i)))
          (list (par-n3--wait (lambda () (= (length got) 25)))
                (equal (nreverse got)
                       (mapcar (lambda (i) (format "message %d" i)) (number-sequence 0 24)))
                (length par-n3a--log))))
      ;; Timers run while a poll waits.
      (par-n3--row 'poll-and-timer
        (let* ((ticks 0) (timer (run-at-time 0 0.02 (lambda () (setq ticks (1+ ticks)))))
               (done nil))
          (url-retrieve (par-n3a--url "/poll") (lambda (_) (setq done t)) nil t t)
          (par-n3--wait (lambda () (and par-n3a--waiting (> ticks 5))))
          (cancel-timer timer)
          (let ((before done))
            (par-n3a--reply (pop par-n3a--waiting) "now")
            (list before (> ticks 5) (par-n3--wait (lambda () done))))))
      ;; A request with a time-out, and the program goes on.
      (par-n3--row 'time-out
        (let ((start (float-time)))
          (list (url-retrieve-synchronously (par-n3a--url "/silent") t t 0.4)
                (< 0.3 (- (float-time) start) 3)
                (with-timeout (0.3 'gave-up)
                  (while t (accept-process-output nil 0.05)))
                (par-n3a--body (url-retrieve-synchronously (par-n3a--url "/id/9") t t 10)))))
      (par-n3--close-all-but par-n3a--server)
      ;; The peer drops the connection: tell, and connect again.
      (par-n3--row 'dropped
        (let ((result nil))
          (url-retrieve (par-n3a--url "/drop") (lambda (status) (setq result (list status)))
                        nil t t)
          (list (par-n3--wait (lambda () result) 3) result)))
      (par-n3--row 'reconnect
        (let* ((events nil) (texts nil) (tries 0) (connect nil))
          (setq connect
                (lambda ()
                  (setq tries (1+ tries))
                  (let ((proc (make-network-process
                               :name "link" :host "127.0.0.1" :coding 'binary :nowait t
                               :service (process-contact par-n3a--server :service)
                               :filter (lambda (_ text) (push text texts))
                               :sentinel
                               (lambda (proc event)
                                 (push event events)
                                 (cond ((string-prefix-p "open" event)
                                        (process-send-string
                                         proc (if (< tries 4) "GET /drop HTTP/1.1\r\n\r\n"
                                                "GET /id/again HTTP/1.1\r\n\r\n")))
                                       ((< tries 4) (run-at-time 0.01 nil connect)))))))
                    proc)))
          (funcall connect)
          (list (par-n3--wait (lambda () (and texts (string-search "again" (car texts)))))
                tries (reverse events))))
      ;; The server restarts on its port.
      (par-n3--row 'server-restart
        (let ((port (process-contact par-n3a--server :service)))
          (delete-process par-n3a--server)
          (let ((down (condition-case err
                          (progn (make-network-process :name "x" :host "127.0.0.1" :service port)
                                 'up)
                        (file-error (nth 2 err)))))
            (setq par-n3a--server
                  (make-network-process :name "phone-link" :server t :service port :host 'local
                                        :family 'ipv4 :coding 'binary :noquery t
                                        :filter #'par-n3a--server-filter))
            (list down (par-n3a--body (url-retrieve-synchronously
                                       (par-n3a--url "/id/back") t t 10))))))
      ;; Events for a long time: the memory does not grow.
      ;; The first run is the warm-up, long enough for a heap to reach the
      ;; size it works with.  A heap may still take one step later, so two
      ;; runs are measured: what leaks grows in both.
      (dolist (name '("http" "https"))
        (par-n3--row (list 'events name)
          (let* ((first (par-n3a--stream name 24000))
                 (before (par-n3a--memory))
                 (second (par-n3a--stream name 12000))
                 (middle (par-n3a--memory))
                 (third (par-n3a--stream name 12000))
                 (growth (min (- middle before) (- (par-n3a--memory) middle))))
            (when (getenv "PAR_N3_MEMORY")
              (message "%s: %d kB, growth %d kB" name before growth))
            (list first (and (equal second third) second) (/ par-n3a--event-bytes 1000000)
                  (if (< growth 12000) 'steady (list 'grew growth)))))))
  (par-n3--close-all)
  (par-n3--stop))

;;; par-net3-apps.el ends here
