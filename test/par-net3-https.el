;;; par-net3-https.el --- url.el over https -*- lexical-binding: t; -*-

;; Loopback only; the server and its certificate are made by
;; fixtures/par-net3-https-server.py.  Port numbers are replaced by PORT.

(load (expand-file-name "fixtures/par-net3-client.el"
                        (file-name-directory load-file-name))
      nil t)

(defmacro par-n3--with-request (&rest body)
  "Run BODY and add what the server saw, without connection numbers."
  `(let ((value (progn ,@body)))
     (list value (mapcar (lambda (r) (replace-regexp-in-string "\\`[0-9]+ " "" r))
                         (par-n3--requests)))))

;; A body which ends with the connection: `url-retrieve-synchronously' can
;; see the closed process before the sentinel has run and then returns nil,
;; so what it returns is undefined.  Wait for the callback instead.
(defun par-n3--until-close (path)
  (let ((buffer nil))
    (url-retrieve (par-n3--url path)
                  (lambda (_status) (setq buffer (current-buffer)))
                  nil t t)
    (par-n3--wait (lambda () buffer) 20)
    (par-n3--response buffer)))

(unwind-protect
    (progn
      (par-n3--start)
      (dolist (path '("/hello" "/utf8" "/close" "/until-end" "/missing"
                      "/chunked?n=0" "/chunked?n=5000" "/chunked-slow"
                      "/moved" "/moved-chain?n=4" "/cut"))
        (par-n3--row (list 'sync path)
          (par-n3--with-request
           (if (member path '("/until-end" "/cut"))
               (par-n3--until-close path)
             (par-n3--sync path))))
        (par-n3--close-all))
      ;; Redirections between hosts and schemes.
      (dolist (to '(("https" "http") ("http" "https")))
        (par-n3--row (list 'moved to)
          (par-n3--with-request
           (par-n3--sync (concat "/moved-host?to="
                                 (url-hexify-string
                                  (par-n3--url "/hello" (cadr to))))
                         (car to))))
        (par-n3--close-all))
      (par-n3--row 'moved-loop
        (let ((url-max-redirections 3))
          (par-n3--with-request (par-n3--async (par-n3--url "/moved-loop")))))
      (par-n3--close-all)
      ;; gzip, asked for and not.
      (dolist (n '(0 100 200000))
        (par-n3--row (list 'gzip n)
          (par-n3--sync (format "/gzip?n=%d" n))))
      (par-n3--row 'no-gzip
        (let ((url-mime-encoding-string nil))
          (par-n3--sync "/gzip?n=5000")))
      (par-n3--close-all)
      ;; Large bodies.
      (dolist (n '(16384 16385 1000000 5000000))
        (par-n3--row (list 'large n)
          (par-n3--sync (format "/large?n=%d" n) nil 60)))
      (par-n3--row 'large-chunked (par-n3--sync "/chunked?n=300000"))
      (par-n3--close-all)
      ;; One connection for several requests, unless told otherwise.
      (par-n3--requests)
      (par-n3--row 'keep-alive
        (list (length (delete-dups
                       (mapcar (lambda (_) (par-n3--sync "/connection"))
                               '(1 2 3))))
              (length (delete-dups (mapcar (lambda (r) (car (split-string r)))
                                           (par-n3--requests))))))
      (par-n3--close-all)
      (par-n3--row 'no-keep-alive
        (let ((url-http-attempt-keepalives nil))
          (dotimes (_ 3)
            (par-n3--sync "/connection")
            ;; The server closes after the answer.  A request made before
            ;; url.el's sentinel has dropped that connection finds it in the
            ;; pool, dead, and fails with `stringp nil' from then on.
            (par-n3--wait
             (lambda () (not (cl-some #'process-live-p (process-list)))))
            (accept-process-output nil 0.05))
          (length (delete-dups (mapcar (lambda (r) (car (split-string r)))
                                       (par-n3--requests))))))
      (par-n3--close-all)
      ;; Bodies that are sent.
      (let ((json (encode-coding-string
                   (json-serialize '(:text "h\u00e9 \u65e5\u672c \U0001f600" :n [1 2]))
                   'utf-8)))
        (dolist (method '("POST" "PUT"))
          (par-n3--row (list 'json method)
            (let ((url-request-method method)
                  (url-request-extra-headers
                   '(("Content-Type" . "application/json; charset=utf-8")))
                  (url-request-data json))
              (let ((buffer (url-retrieve-synchronously (par-n3--url "/echo") t t 20)))
                (prog1 (with-current-buffer buffer
                         (goto-char url-http-end-of-headers)
                         (json-parse-buffer))
                  (kill-buffer buffer))))))
        (par-n3--row 'multibyte-data
          (let ((url-request-method "POST")
                (url-request-data "\u65e5\u672c"))
            (par-n3--sync "/echo"))))
      (par-n3--row 'delete
        (let ((url-request-method "DELETE")) (par-n3--sync "/echo")))
      (par-n3--row 'post-large
        (let ((url-request-method "POST")
              (url-request-data (make-string 1500000 ?x)))
          (par-n3--sync "/size" nil 60)))
      (par-n3--requests)
      (par-n3--row 'post-moved
        (let ((url-request-method "POST") (url-request-data "a=1"))
          (par-n3--with-request (par-n3--sync "/post-moved"))))
      (par-n3--close-all)
      (par-n3--requests)
      ;; Asynchronous.
      (dolist (path '("/hello" "/moved" "/missing" "/chunked-slow" "/gzip?n=3000"))
        (par-n3--row (list 'async path) (par-n3--async (par-n3--url path))))
      (par-n3--close-all)
      (par-n3--row 'concurrent
        (let ((results nil))
          (dotimes (i 8)
            (url-retrieve (par-n3--url (format "/slow?n=%d" (* 40 (- 8 i))))
                          (lambda (_status)
                            (push (nth 3 (par-n3--response (current-buffer)))
                                  results))
                          nil t t))
          (list (par-n3--wait (lambda () (= (length results) 8)) 20)
                (sort results #'string<))))
      (par-n3--close-all)
      (par-n3--requests)
      ;; Cancelling.
      (par-n3--row 'cancelled
        (let* ((called nil)
               (buffer (url-retrieve (par-n3--url "/never")
                                     (lambda (&rest _) (setq called t)) nil t t))
               (process (get-buffer-process buffer)))
          (list (par-n3--wait (lambda () (eq (process-status process) 'open)))
                (par-n3--wait
                 (lambda () (file-exists-p (expand-file-name "requests" par-n3--dir))))
                (kill-buffer buffer) (buffer-live-p buffer)
                (process-status process)
                (progn (par-n3--wait #'ignore 1) called)
                (par-n3--sync "/hello"))))
      (par-n3--close-all)
      (par-n3--row 'timed-out
        (let ((start (float-time)))
          (list (par-n3--response
                 (url-retrieve-synchronously (par-n3--url "/never") t t 0.5))
                (< 0.4 (- (float-time) start) 5))))
      (par-n3--close-all)
      ;; Certificates.  Nobody can be asked, so the answer is no.
      (par-n3--row 'other-host (par-n3--sync "/hello" "other" 3))
      (par-n3--close-all)
      (par-n3--row 'other-host-async (par-n3--async (par-n3--url "/hello" "http")))
      (par-n3--close-all)
      (par-n3--row 'untrusted
        (let ((gnutls-trustfiles nil)) (par-n3--sync "/hello" nil 3)))
      (par-n3--close-all)
      (par-n3--row 'insert-file-contents
        (with-temp-buffer
          (list (cadr (url-insert-file-contents (par-n3--url "/utf8")))
                (buffer-string) enable-multibyte-characters)))
      (par-n3--row 'copy-file
        (let ((file (expand-file-name "copy" par-n3--dir)))
          (url-copy-file (par-n3--url "/large?n=70000") file t)
          (file-attribute-size (file-attributes file)))))
  (par-n3--close-all)
  (par-n3--stop))

;;; par-net3-https.el ends here
