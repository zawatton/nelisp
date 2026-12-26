;;; par-network-url.el --- http:// from a loopback server -*- lexical-binding: t; -*-

;; The server is Lisp, in this process.  Port numbers are replaced by PORT.

(require 'url)
(require 'url-http)

(setq url-user-agent "par-url" url-cookie-untrusted-urls '(".*"))

(defvar par-url--requests nil)

(defun par-url--respond (proc status headers body)
  (process-send-string
   proc (concat "HTTP/1.1 " status "\r\n"
                (mapconcat (lambda (h) (concat h "\r\n")) headers "")
                "\r\n" body))
  (process-send-eof proc)
  (delete-process proc))

(defun par-url--serve (proc request)
  (let* ((line (car (split-string request "\r\n")))
         (path (cadr (split-string line " ")))
         (length (lambda (b) (format "Content-Length: %d" (string-bytes b)))))
    (cond
     ((equal path "/hello")
      (par-url--respond proc "200 OK"
                        (list "Content-Type: text/plain" "Connection: close"
                              (funcall length "hello\n"))
                        "hello\n"))
     ((equal path "/utf8")
      (let ((body (encode-coding-string "h\u00e9 \u65e5\n" 'utf-8)))
        (par-url--respond proc "200 OK"
                          (list "Content-Type: text/plain; charset=utf-8"
                                "Connection: close" (funcall length body))
                          body)))
     ((equal path "/chunked")
      (par-url--respond proc "200 OK"
                        (list "Content-Type: text/plain"
                              "Transfer-Encoding: chunked" "Connection: close")
                        "4\r\nabcd\r\n3\r\nefg\r\n0\r\n\r\n"))
     ((equal path "/eof")
      (par-url--respond proc "200 OK"
                        (list "Content-Type: text/plain" "Connection: close")
                        "until the connection closes"))
     ((equal path "/moved")
      (par-url--respond proc "302 Found"
                        (list "Location: /hello" "Content-Length: 0"
                              "Connection: close")
                        ""))
     ((equal path "/post")
      (let ((body (cadr (split-string request "\r\n\r\n"))))
        (par-url--respond proc "200 OK"
                          (list "Content-Type: text/plain" "Connection: close"
                                (funcall length body))
                          body)))
     (t (par-url--respond proc "404 Not Found"
                          (list "Content-Length: 5" "Connection: close")
                          "none\n")))))

(defun par-url--filter (proc string)
  (let* ((all (concat (or (process-get proc :request) "") string))
         (end (string-search "\r\n\r\n" all)))
    (process-put proc :request all)
    (when (and end
               (let ((need (and (string-match "^Content-length: *\\([0-9]+\\)" all)
                                (string-to-number (match-string 1 all)))))
                 (or (null need) (>= (- (length all) end 4) need))))
      (push all par-url--requests)
      (par-url--serve proc all))))

(defvar par-url--server
  (make-network-process :name "par-url-srv" :server t :host 'local
                        :family 'ipv4 :service t :coding 'binary
                        :filter #'par-url--filter))

(defun par-url--url (path)
  (format "http://127.0.0.1:%d%s" (process-contact par-url--server :service) path))

(defun par-url--response (buffer)
  "Return the status line, the content headers and the body in BUFFER."
  (if (not (bufferp buffer))
      buffer
    (with-current-buffer buffer
      (goto-char (point-min))
      (let ((status (buffer-substring (point) (line-end-position)))
            (body (progn (goto-char (point-min))
                         (if (re-search-forward "^\r?\n" nil t)
                             (buffer-substring (point) (point-max))
                           'no-body))))
        (list status
              (and (stringp body) (string-to-list body))
              enable-multibyte-characters
              (and (boundp 'url-http-response-status) url-http-response-status))))))

(defmacro par-url--try (label &rest body)
  `(progn (setq par-url--requests nil)
          (let ((print-escape-newlines t)
                (print-escape-control-characters t))
            (prin1 (cons ,label (condition-case err (progn ,@body)
                                  (error (list 'signalled (car err)))))))
          (terpri)))

(defun par-url--request-lines ()
  (mapcar (lambda (r) (car (split-string r "\r\n"))) (reverse par-url--requests)))

(dolist (path '("/hello" "/utf8" "/chunked" "/eof" "/moved" "/missing"))
  (par-url--try (list 'sync path)
    (let ((response (par-url--response
                     (url-retrieve-synchronously (par-url--url path) t t 10))))
      (list response (par-url--request-lines)))))

(par-url--try 'post
  (let ((url-request-method "POST")
        (url-request-data "a=1&b=2")
        (url-request-extra-headers
         '(("Content-Type" . "application/x-www-form-urlencoded"))))
    (list (par-url--response
           (url-retrieve-synchronously (par-url--url "/post") t t 10))
          (par-url--request-lines))))

(defun par-url--async (url)
  (let* ((result nil)
         (buffer (url-retrieve
                  url (lambda (status &rest args)
                        (setq result (list (plist-get status :error)
                                           (and (plist-get status :redirect) t)
                                           args
                                           (par-url--response (current-buffer)))))
                  '(extra) t t))
         (deadline (+ (float-time) 10)))
    (while (and (not result) (< (float-time) deadline))
      (accept-process-output nil 0.02))
    (list (bufferp buffer) result)))

(dolist (path '("/hello" "/moved" "/missing"))
  (par-url--try (list 'async path)
    (par-url--async (par-url--url path))))

(par-url--try 'refused
  (let ((port (let* ((s (make-network-process :name "tmp" :server t :host 'local
                                              :family 'ipv4 :service t))
                     (n (process-contact s :service)))
                (delete-process s)
                n)))
    (let ((b (url-retrieve-synchronously
              (format "http://127.0.0.1:%d/" port) t t 10)))
      (list (bufferp b) (par-url--response b)))))

(delete-process par-url--server)
