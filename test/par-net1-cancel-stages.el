;;; par-net1-cancel-stages.el --- cancel in the handshake, body, redirect -*- lexical-binding: t; -*-

(let ((package-root
       (expand-file-name "../packages" (file-name-directory load-file-name))))
  (dolist (directory (directory-files package-root t))
    (let ((source (expand-file-name "src" directory)))
      (when (file-directory-p source) (add-to-list 'load-path source)))))
(require 'nelisp-http)
(dolist (name '("http_proxy" "https_proxy" "all_proxy" "no_proxy"))
  (setenv name nil)
  (setenv (upcase name) nil))
(setq url-proxy-services nil)

(defvar par-net1--held 0)

(defun par-net1--filter (process bytes)
  (unless (process-get process :handled)
    (let ((request (concat (or (process-get process :request) "") bytes)))
      (process-put process :request request)
      (cond
       ;; A TLS hello: take it and never answer.
       ((string-prefix-p (unibyte-string 22 3) request)
        (process-put process :handled t)
        (setq par-net1--held (1+ par-net1--held)))
       ((string-search "\r\n\r\n" request)
        (process-put process :handled t)
        (cond
         ((string-search "GET /body " request)
          (process-send-string
           process "HTTP/1.1 200 OK\r\nContent-Length: 100\r\n\r\npartial")
          (setq par-net1--held (1+ par-net1--held)))
         ((string-search "GET /moved " request)
          (process-send-string
           process (concat "HTTP/1.1 302 Found\r\nLocation: /hold\r\n"
                           "Content-Length: 0\r\nConnection: close\r\n\r\n"))
          (delete-process process))
         ((string-search "GET /moved-ok " request)
          (process-send-string
           process (concat "HTTP/1.1 302 Found\r\nLocation: /ok\r\n"
                           "Content-Length: 0\r\nConnection: close\r\n\r\n"))
          (delete-process process))
         ((string-search "GET /ok " request)
          (process-send-string
           process (concat "HTTP/1.1 200 OK\r\nContent-Length: 2\r\n"
                           "Connection: close\r\n\r\nok"))
          (delete-process process))
         (t (setq par-net1--held (1+ par-net1--held)))))))))

(defun par-net1--census ()
  (list (length (process-list))
        (length (buffer-list))
        (length timer-list)
        (length (directory-files "/proc/self/fd" nil "^[0-9]+$"))))

(defun par-net1--wait (predicate)
  (let ((deadline (+ (float-time) 10)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.01))
    (funcall predicate)))

(defun par-net1--stage (port url timeout cancel)
  "Start URL, cancel it once the server holds it, or wait for TIMEOUT.
Return the number of callbacks and whether the last one was an error."
  (let ((calls 0) (failed nil)
        (held (1+ par-net1--held)))
    (let ((process (nelisp-http-request-async
                    "GET" (format url port) nil timeout nil
                    (lambda (_response err)
                      (setq calls (1+ calls) failed (and err t))))))
      (par-net1--wait (lambda () (or (> calls 0) (>= par-net1--held held))))
      (accept-process-output nil 0.05)
      (when (and cancel (processp process))
        (delete-process process))
      (par-net1--wait (lambda () (> calls 0)))
      (accept-process-output nil 0.05))
    (list calls failed)))

(let* ((server (make-network-process
                :name "net1-stages" :server t :host 'local :family 'ipv4
                :service t :coding 'binary :filter #'par-net1--filter))
       (port (process-contact server :service))
       results census)
  (unwind-protect
      (progn
        ;; Descriptors and timers that are made once are not leaks.
        (par-net1--stage port "http://127.0.0.1:%d/ok" 20 nil)
        (par-net1--stage port "https://127.0.0.1:%d/" 20 t)
        (setq census (par-net1--census))
        (dolist (stage '(("http://127.0.0.1:%d/body" 20 t)
                         ("https://127.0.0.1:%d/" 20 t)
                         ("http://127.0.0.1:%d/moved" 1 nil)
                         ("http://127.0.0.1:%d/moved-ok" 20 nil)))
          (let ((seen nil))
            (dotimes (_ (if (nth 2 stage) 20 3))
              (let ((one (apply #'par-net1--stage port stage)))
                (unless (member one seen) (push one seen))))
            ;; The server's side of each connection closes on its own.
            (par-net1--wait
             (lambda () (<= (length (process-list)) (car census))))
            (let ((now (par-net1--census)))
              (push (list seen (cl-every #'>= census now)) results))))
        (dolist (result (nreverse results))
          (prin1 result)
          (terpri)))
    (delete-process server)))

;;; par-net1-cancel-stages.el ends here
