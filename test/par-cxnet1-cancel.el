;;; par-cxnet1-cancel.el --- async cancellation cleanup census -*- lexical-binding: t; -*-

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

(defvar par-cxnet1-cancel--hold-ready 0)
(defvar par-cxnet1-cancel--request-count 0)
(defvar par-cxnet1-cancel--callbacks 0)
(defvar par-cxnet1-cancel--cancelled 0)
(defvar par-cxnet1-cancel--cancel-errors 0)
(defvar par-cxnet1-cancel--refused 0)
(defvar par-cxnet1-cancel--completed 0)
(defvar par-cxnet1-cancel--other 0)

(defun par-cxnet1-cancel--filter (process bytes)
  (let ((request (concat (or (process-get process :request) "") bytes)))
    (process-put process :request request)
    (when (and (not (process-get process :handled))
               (string-search "\r\n\r\n" request))
      (process-put process :handled t)
      (setq par-cxnet1-cancel--request-count
            (1+ par-cxnet1-cancel--request-count))
      (let* ((line (car (split-string request "\r\n")))
             (path (cadr (split-string line " "))))
        (cond
         ((equal path "/hold")
          (setq par-cxnet1-cancel--hold-ready
                (1+ par-cxnet1-cancel--hold-ready)))
         ((equal path "/refuse") (delete-process process))
         (t
          (process-send-string
           process
           "HTTP/1.1 200 OK\r\nContent-Length: 2\r\nConnection: close\r\n\r\nok")))))))

(defun par-cxnet1-cancel--census ()
  (list (length (process-list))
        (length (buffer-list))
        (length timer-list)
        (length (directory-files "/proc/self/fd" nil "^[0-9]+$"))))

(defun par-cxnet1-cancel--wait (predicate)
  (let ((deadline (+ (float-time) 10)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.01))
    (funcall predicate)))

(defun par-cxnet1-cancel--server ()
  (let ((port 38700)
        server)
    (while (and (< port 38800) (not server))
      (setq server
            (condition-case nil
                (make-network-process
                 :name "cxnet1-cancel" :server t :host 'local
                 :family 'ipv4 :service port :coding 'binary
                 :filter #'par-cxnet1-cancel--filter)
              (error nil)))
      (unless server (setq port (1+ port))))
    (unless server (error "cxnet1: cannot start local server"))
    (cons server port)))

(defun par-cxnet1-cancel--warm ()
  "Do one request before the census: descriptors opened once are not leaks."
  (let* ((listener (par-cxnet1-cancel--server))
         (done nil))
    (nelisp-http-request-async
     "GET" (format "http://127.0.0.1:%d/ok" (cdr listener)) nil 20 nil
     (lambda (_response _err) (setq done t)))
    (par-cxnet1-cancel--wait (lambda () done))
    (delete-process (car listener))
    (par-cxnet1-cancel--wait
     (lambda () (not (cl-some #'process-live-p (process-list)))))))

(defun par-cxnet1-cancel--callback (kind)
  (lambda (response err)
    (setq par-cxnet1-cancel--callbacks
          (1+ par-cxnet1-cancel--callbacks))
    (cond
     ((and (equal kind "hold") err)
      (setq par-cxnet1-cancel--cancel-errors
            (1+ par-cxnet1-cancel--cancel-errors)))
     ((and (equal kind "refuse") err)
      (setq par-cxnet1-cancel--refused (1+ par-cxnet1-cancel--refused)))
     ((and (equal kind "ok") response
           (= (plist-get response :status) 200))
      (setq par-cxnet1-cancel--completed
            (1+ par-cxnet1-cancel--completed)))
     ((equal kind "ok")
      (setq par-cxnet1-cancel--other (1+ par-cxnet1-cancel--other))))))

(let ((_warm (par-cxnet1-cancel--warm))
      (before (par-cxnet1-cancel--census))
      (server nil)
      (port nil)
      (par-cxnet1-cancel--cancelled 0)
      (par-cxnet1-cancel--cancel-errors 0)
      (par-cxnet1-cancel--refused 0)
      (par-cxnet1-cancel--completed 0)
      (par-cxnet1-cancel--other 0)
      (par-cxnet1-cancel--callbacks 0)
      (handles nil))
  (unwind-protect
      (progn
        (setq par-cxnet1-cancel--hold-ready 0
              par-cxnet1-cancel--request-count 0)
        (let ((listener (par-cxnet1-cancel--server)))
          (setq server (car listener)
                port (cdr listener)))
        (dotimes (_ 67)
          (let ((ready (1+ par-cxnet1-cancel--hold-ready)))
            (let ((process
                   (nelisp-http-request-async
                    "GET"
                    (format "http://127.0.0.1:%d/hold"
                            port)
                    nil 20 nil
                    (par-cxnet1-cancel--callback "hold"))))
              (push process handles)
              (unless (par-cxnet1-cancel--wait
                       (lambda () (>= par-cxnet1-cancel--hold-ready ready)))
                (error "cxnet1: local request was not accepted"))
              (when (processp process)
                (delete-process process)
                (setq par-cxnet1-cancel--cancelled
                      (1+ par-cxnet1-cancel--cancelled))))))
        (dolist (kind '("refuse" "ok"))
          (let ((remaining (if (equal kind "refuse") 66 67)))
            (while (> remaining 0)
              (let* ((batch (min 10 remaining))
                     (target (+ par-cxnet1-cancel--callbacks batch)))
                (dotimes (_ batch)
                  (push
                   (nelisp-http-request-async
                    "GET"
                    (format "http://127.0.0.1:%d/%s"
                            port kind)
                    nil 20 nil
                    (par-cxnet1-cancel--callback kind))
                   handles))
                (unless (par-cxnet1-cancel--wait
                         (lambda () (>= par-cxnet1-cancel--callbacks target)))
                  (error "cxnet1: request batch did not finish"))
                (setq remaining (- remaining batch))))))
        (par-cxnet1-cancel--wait
         (lambda () (and (= par-cxnet1-cancel--hold-ready 67)
                         (>= par-cxnet1-cancel--callbacks 133))))
        (par-cxnet1-cancel--wait
         (lambda () (= par-cxnet1-cancel--callbacks 200)))
        (when (process-live-p server) (delete-process server))
        (par-cxnet1-cancel--wait
         (lambda () (not (cl-some #'process-live-p (process-list)))))
        (prin1 (list par-cxnet1-cancel--callbacks
                     par-cxnet1-cancel--cancelled
                     par-cxnet1-cancel--cancel-errors
                     par-cxnet1-cancel--refused
                     par-cxnet1-cancel--completed
                     par-cxnet1-cancel--other
                     (cl-every #'>= before (par-cxnet1-cancel--census))))
        (terpri))
    (when (and (processp server) (process-live-p server))
      (delete-process server))))

;;; par-cxnet1-cancel.el ends here
