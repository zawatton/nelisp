;;; par-net3-client.el --- shared by the par-net3 https tests -*- lexical-binding: t; -*-

;; No proxy of the environment.
(dolist (name '("http_proxy" "https_proxy" "all_proxy" "no_proxy"))
  (setenv name nil)
  (setenv (upcase name) nil))

(require 'cl-lib)
(require 'url)
(require 'url-http)
(require 'gnutls)
(require 'nsm)

(defvar par-n3--fixtures (file-name-directory load-file-name))
(defvar par-n3--dir (file-name-as-directory (make-temp-file "par-n3" t)))
(defvar par-n3--ports nil)

(setq nsm-settings-file (expand-file-name "nsm" par-n3--dir)
      nsm-trust-local-network nil
      gnutls-verify-error nil
      gnutls-algorithm-priority nil
      gnutls-trustfiles (list (expand-file-name "root.pem" par-n3--dir))
      url-configuration-directory (expand-file-name "url" par-n3--dir)
      url-user-agent "par-n3"
      url-show-status nil)

(defun par-n3--start (&rest arguments)
  "Start the server and read its ports."
  (set-file-modes par-n3--dir #o700)
  (apply #'call-process "python3" nil 0 nil
         (expand-file-name "par-net3-https-server.py" par-n3--fixtures)
         (directory-file-name par-n3--dir) arguments)
  (let ((ports (expand-file-name "ports" par-n3--dir)) (tries 0))
    (while (and (< tries 600) (not (file-exists-p ports)))
      (setq tries (1+ tries))
      (sleep-for 0.05))
    (with-temp-buffer
      (insert-file-contents ports)
      (while (re-search-forward "^\\(\\S-+\\) \\([0-9]+\\)$" nil t)
        (push (cons (match-string 1) (string-to-number (match-string 2)))
              par-n3--ports)))))

(defun par-n3--stop ()
  (write-region "" nil (expand-file-name "stop" par-n3--dir) nil 'silent)
  (sleep-for 0.2)
  (delete-directory par-n3--dir t))

(defun par-n3--url (path &optional name)
  (let ((name (or name "https")))
    (format "%s://localhost:%d%s" (if (equal name "http") "http" "https")
            (cdr (assoc name par-n3--ports)) path)))

(defun par-n3--requests ()
  "Return the requests that the server saw since the last call."
  (let ((file (expand-file-name "requests" par-n3--dir)))
    (when (file-exists-p file)
      (prog1 (with-temp-buffer
               (insert-file-contents file)
               (split-string (buffer-string) "\n" t))
        (delete-file file)))))

(defun par-n3--clean (value)
  (cond ((and (integerp value) (rassq value par-n3--ports)) 'PORT)
        ((stringp value)
         (replace-regexp-in-string "\\(:\\|%3A\\)[0-9]\\{4,5\\}\\b" "\\1PORT" value))
        ((processp value) 'process)
        ;; The status of the peer names a certificate that is new each time.
        ((eq (car-safe value) :peer)
         (cons :peer (cons (and (cadr value) t) (par-n3--clean (cddr value)))))
        ((bufferp value) 'buffer)
        ((consp value)
         (cons (par-n3--clean (car value)) (par-n3--clean (cdr value))))
        (t value)))

(defun par-n3--close-all-but (keep)
  "Forget and close every connection but the process KEEP."
  (clrhash url-http-open-connections)
  (let ((kill-buffer-query-functions nil))
    (dolist (p (remq keep (process-list)))
      (set-process-sentinel p #'ignore)
      (delete-process p))))

(defun par-n3--close-all () (par-n3--close-all-but nil))

(defmacro par-n3--row (label &rest body)
  (declare (indent 1))
  `(let ((print-escape-newlines t) (kill-buffer-query-functions nil))
     (prin1 (par-n3--clean
             (list ,label (condition-case err (progn ,@body)
                            (error (cons 'signalled err))))))
     (terpri)))

(defun par-n3--wait (predicate &optional seconds)
  (let ((end (+ (float-time) (or seconds 10))))
    (while (and (not (funcall predicate)) (< (float-time) end))
      (accept-process-output nil 0.02))
    (and (funcall predicate) t)))

(defun par-n3--response (buffer)
  "Return (STATUS HEADERS BODY) of the response in BUFFER, and kill it.
A body of more than 200 characters is shown as its size and hash."
  (if (not (buffer-live-p buffer))
      (list 'no-buffer buffer)
    (with-current-buffer buffer
      (goto-char (point-min))
      (let* ((status (buffer-substring (point) (line-end-position)))
             (end (and (re-search-forward "^\r?\n" nil t) (point)))
             (body (and end (buffer-substring end (point-max)))))
        (prog1
            (list status
                  (and (boundp 'url-http-response-status) url-http-response-status)
                  enable-multibyte-characters
                  (cond ((null body) 'no-body)
                        ((<= (length body) 200) body)
                        (t (list (length body)
                                 (secure-hash 'sha1 (string-as-unibyte body))))))
          (kill-buffer buffer))))))

(defun par-n3--sync (path &optional name timeout)
  (par-n3--response
   (url-retrieve-synchronously (par-n3--url path name) t t (or timeout 20))))

(defun par-n3--async (url)
  "Retrieve URL and return what the callback got."
  (let ((result nil))
    (url-retrieve url (lambda (status &rest args)
                        (setq result (list status args
                                           (par-n3--response (current-buffer)))))
                  '(extra) t t)
    (par-n3--wait (lambda () result) 20)
    result))
