;;; par-gnutls-session.el --- TLS connections and verification -*- lexical-binding: t; -*-

;; The peers are in fixtures/par-gnutls-server.py, with a private CA made for
;; this run.  GNU Emacs connects with `make-network-process'.  NeLisp has no
;; socket process yet, so a pipe process stands for the connection and
;; `emacs-tls-ffi-attach' gives it a loopback socket; everything between
;; connecting and transferring data is the same code.

(require 'cl-lib)
(require 'gnutls)
(require 'nsm)

(defvar par-tls-nelisp (fboundp 'emacs-tls-ffi-attach))
(defvar par-tls-directory (file-name-as-directory (make-temp-file "par-tls" t)))
(defvar par-tls-ports nil)
(defvar par-tls-output "")
(defvar par-tls-transports nil)

(defun par-tls-file (name) (expand-file-name name par-tls-directory))

(defun par-tls-start-server ()
  (set-file-modes par-tls-directory #o700)
  (call-process "python3" nil 0 nil
                (expand-file-name "fixtures/par-gnutls-server.py"
                                  (file-name-directory load-file-name))
                (directory-file-name par-tls-directory))
  (let ((tries 0))
    (while (and (< tries 600) (not (file-exists-p (par-tls-file "ports"))))
      (setq tries (1+ tries))
      (sleep-for 0.05)))
  (with-temp-buffer
    (insert-file-contents (par-tls-file "ports"))
    (while (re-search-forward "^\\(\\S-+\\) \\([0-9]+\\)$" nil t)
      (push (cons (match-string 1) (string-to-number (match-string 2)))
            par-tls-ports))))

;;; The two ways to have a connection.

(defun par-tls-filter (_process text) (setq par-tls-output (concat par-tls-output text)))

(defun par-tls-connect (peer)
  "Open a TCP connection to PEER, without TLS."
  (setq par-tls-output "")
  (let ((port (cdr (assoc peer par-tls-ports))))
    (if par-tls-nelisp
        (let ((process (make-pipe-process :name "par-tls" :noquery t))
              (fd (emacs-network-ffi-client-tcp "127.0.0.1" port)))
          (push (list process fd (emacs-tls-ffi-attach process fd)) par-tls-transports)
          process)
      (make-network-process :name "par-tls" :host "127.0.0.1" :service port
                            :coding 'binary :noquery t :sentinel #'ignore
                            :filter #'par-tls-filter))))

(defun par-tls-connect-nowait (peer parameters)
  "Connect to PEER and shake hands with PARAMETERS without blocking.
Return (PROCESS RESULT), RESULT being `open' or `failed'."
  (setq par-tls-output "")
  (let ((port (cdr (assoc peer par-tls-ports)))
        (boot (cons 'gnutls-x509pki parameters))
        (end (+ (float-time) 20)))
    (if par-tls-nelisp
        (let* ((process (make-pipe-process :name "par-tls" :noquery t))
               (fd (emacs-network-ffi--socket 2 1 0))
               (status 'connecting))
          (emacs-network-ffi--set-nonblocking fd)
          (emacs-network-ffi--connect-inet fd "127.0.0.1" port)
          (push (list process fd (emacs-tls-ffi-attach
                                  process fd t (list :host "127.0.0.1" :service port)))
                par-tls-transports)
          (gnutls-asynchronous-parameters process boot)
          (while (and (eq status 'connecting) (< (float-time) end))
            (setq status (emacs-tls-ffi-continue process))
            (when (eq status 'connecting) (sleep-for 0.01)))
          (list process (if (eq status 'connected) 'open (car-safe status))))
      (let ((process (make-network-process
                      :name "par-tls" :host "127.0.0.1" :service port :nowait t
                      :coding 'binary :noquery t :sentinel #'ignore
                      :filter #'par-tls-filter :tls-parameters boot)))
        (while (and (eq (process-status process) 'connect) (< (float-time) end))
          (accept-process-output process 0.01))
        (list process (process-status process))))))

(defun par-tls-exchange (process text)
  "Send TEXT to PROCESS and return all it answers until it closes."
  (if par-tls-nelisp
      (let* ((io (nth 2 (assq process par-tls-transports)))
             (start 0) (chunks nil) (data nil) (end (+ (float-time) 40)))
        (while (and (not (equal data "")) (< (float-time) end))
          (when (< start (length text))
            (setq start (+ start (funcall (cdr io) text start))))
          (setq data (funcall (car io) 65536))
          (if data (push data chunks) (sleep-for 0.002)))
        (apply #'concat (nreverse chunks)))
    (process-send-string process text)
    (let ((end (+ (float-time) 40)))
      (while (and (memq (process-status process) '(open run)) (< (float-time) end))
        (accept-process-output process 0.01)))
    par-tls-output))

(defun par-tls-delete (process)
  (when par-tls-nelisp
    (gnutls-deinit process)
    (emacs-network-ffi--close (nth 1 (assq process par-tls-transports))))
  (delete-process process))

;;; What to print.

(defun par-tls-openssl (name &rest arguments)
  "Return what openssl x509 prints for certificate NAME."
  (with-temp-buffer
    (apply #'call-process "openssl" nil t nil "x509" "-noout" "-in"
           (par-tls-file (concat name ".pem")) arguments)
    (string-trim (downcase (replace-regexp-in-string ".*=" "" (buffer-string))))))

(defun par-tls-certificate (certificate)
  "Return the parts of CERTIFICATE that are the same in each run.
Compare the others with openssl."
  (let ((name (string-remove-prefix "CN=" (plist-get certificate :subject))))
    (cl-loop for (key value) on certificate by #'cddr
             collect key
             collect
             (pcase key
               (:serial-number (equal (replace-regexp-in-string ":" "" value)
                                      (par-tls-openssl name "-serial")))
               (:certificate-id (equal value
                                       (concat "sha1:" (par-tls-openssl name "-fingerprint"
                                                                        "-sha1"))))
               ((or :public-key-id :public-key-id-sha256)
                (list (length value) (and (string-match "\\`[^:]+" value) (match-string 0 value))))
               (:pem (equal value (with-temp-buffer
                                    (insert-file-contents (par-tls-file (concat name ".pem")))
                                    (buffer-string))))
               (_ value)))))

(defun par-tls-status (process)
  (let ((status (gnutls-peer-status process)))
    (cl-loop for (key value) on status by #'cddr
             collect key
             collect (pcase key
                       (:certificates (mapcar #'par-tls-certificate value))
                       (:certificate (equal value (car (plist-get status :certificates))))
                       (_ value)))))

(defmacro par-tls-try (label &rest body)
  (declare (indent 1))
  `(progn
     (prin1 (list ,label (condition-case err (progn ,@body) (error (list 'error err)))))
     (terpri)))

(defun par-tls-parameters (&rest more)
  "Return MORE and defaults: our CA, name localhost, and all checks."
  (append more (list :hostname "localhost" :trustfiles (list (par-tls-file "root.pem"))
                     :verify-error t)))

(defun par-tls-row (label peer &rest more)
  "Boot TLS with PEER and MORE parameters; print results under LABEL."
  (par-tls-try label
    (let* ((process (par-tls-connect peer))
           (result (condition-case err
                       (gnutls-boot process 'gnutls-x509pki
                                    (apply #'par-tls-parameters more))
                     (error (list 'error err)))))
      (unwind-protect
          (list result (gnutls-get-initstage process)
                (plist-get (gnutls-peer-status process) :warnings)
                (plist-get (gnutls-peer-status process) :protocol)
                (and (eq result t) (par-tls-exchange process "hello\n")))
        (par-tls-delete process)))))

(defun par-tls-row-nowait (label peer &rest more)
  (par-tls-try (list 'nowait label)
    (let* ((pair (par-tls-connect-nowait peer (apply #'par-tls-parameters more)))
           (process (car pair)))
      (unwind-protect
          (list (cadr pair)
                (plist-get (gnutls-peer-status process) :warnings)
                (and (eq (cadr pair) 'open) (par-tls-exchange process "hello\n")))
        (par-tls-delete process)))))

(unwind-protect
    (progn
      (par-tls-start-server)
      ;; Everything about a good connection.
      (par-tls-try 'status
        (let ((process (par-tls-connect "chain")))
          (unwind-protect
              (list (gnutls-get-initstage process)
                    (gnutls-boot process 'gnutls-x509pki (par-tls-parameters))
                    (gnutls-get-initstage process)
                    (par-tls-status process))
            (par-tls-delete process))))
      (par-tls-try 'status-tls12
        (let ((process (par-tls-connect "good")))
          (unwind-protect
              (list (gnutls-boot process 'gnutls-x509pki
                                 (par-tls-parameters :priority "NORMAL:-VERS-ALL:+VERS-TLS1.2"))
                    (par-tls-status process)
                    (gnutls-bye process t)
                    (plist-get (gnutls-peer-status process) :certificates)
                    (gnutls-deinit process)
                    (gnutls-get-initstage process)
                    (gnutls-peer-status process)
                    (gnutls-deinit process))
            (par-tls-delete process))))
      (par-tls-try 'format
        (let ((text (gnutls-format-certificate
                     (with-temp-buffer
                       (insert-file-contents (par-tls-file "good.pem"))
                       (buffer-string)))))
          (list (multibyte-string-p text)
                (and (string-match "Subject: CN=good\n" text) t)
                (and (string-match "DNSname: localhost\n" text) t))))
      ;; Verification: all checks.
      (dolist (peer '("good" "chain" "incomplete" "expired" "future" "other" "alone"
                      "revoked" "old" "client"))
        (par-tls-row (list peer 'checked) peer))
      ;; No check: GNU reports the problems to nsm.el through the status.
      (dolist (peer '("good" "incomplete" "expired" "future" "other" "alone"))
        (par-tls-row (list peer 'unchecked) peer :verify-error nil))
      ;; One check of the two.
      (dolist (peer '("expired" "other"))
        (par-tls-row (list peer 'trustfiles) peer :verify-error '(:trustfiles))
        (par-tls-row (list peer 'hostname) peer :verify-error '(:hostname)))
      (par-tls-row 'no-trust "good" :trustfiles nil)
      (par-tls-row 'no-trust-unchecked "good" :trustfiles nil :verify-error nil)
      (par-tls-row 'crl "revoked" :crlfiles (list (par-tls-file "root.crl")))
      (par-tls-row 'crl-good "good" :crlfiles (list (par-tls-file "root.crl")))
      (par-tls-row 'crl-unchecked "revoked" :verify-error nil
                   :crlfiles (list (par-tls-file "root.crl")))
      (par-tls-row 'address "good" :hostname "127.0.0.1")
      (par-tls-row 'address-wrong "good" :hostname "127.0.0.2")
      (par-tls-row 'name-with-nul "good" :hostname "localhost\0.evil.example")
      (par-tls-row 'name-with-nul-wrong "good" :hostname "evil.example\0localhost")
      (par-tls-row 'verify-error-bad "good" :verify-error 'x)
      (par-tls-row 'loglevel "good" :loglevel 0)
      ;; Client certificate.
      (let ((key (par-tls-file "client.key")) (secret (par-tls-file "client-secret.key"))
            (certificate (par-tls-file "client.pem")))
        (par-tls-row 'keylist "client" :keylist (list (list key certificate)))
        (par-tls-row 'keylist-password "client" :keylist (list (list secret certificate))
                     :pass "sesame")
        (par-tls-row 'keylist-password-wrong "client"
                     :keylist (list (list secret certificate)) :pass "other")
        (par-tls-row 'keylist-mismatch "client"
                     :keylist (list (list (par-tls-file "good.key") certificate))))
      ;; Protocol versions.
      (par-tls-row 'old-allowed "old" :priority "NORMAL:-VERS-ALL:+VERS-TLS1.1:%COMPAT"
                   :verify-error nil)
      (par-tls-row 'version-conflict "old" :priority "NORMAL:-VERS-ALL:+VERS-TLS1.3")
      ;; Broken peers.
      (dolist (peer '("cut-handshake" "close-first" "clear-text"))
        (par-tls-row peer peer)
        (par-tls-row-nowait peer peer))
      ;; Without blocking.
      (dolist (peer '("good" "chain" "incomplete" "expired" "other" "alone"))
        (par-tls-row-nowait (list peer 'checked) peer))
      (dolist (peer '("expired" "other"))
        (par-tls-row-nowait (list peer 'unchecked) peer :verify-error nil))
      (cl-letf (((symbol-function 'nsm-verify-connection)
                 (lambda (process host port &rest _)
                   (prin1 (list host (integerp port)
                                (plist-get (gnutls-peer-status process) :warnings)))
                   (terpri)
                   process)))
        (dolist (peer '("good" "expired" "other"))
          (par-tls-row-nowait (list peer 'accepted) peer :verify-error nil)))
      ;; Data.
      (dolist (row '(("size" . "size 1000000\n") ("big" . "big 1000000\n")
                     ("cut" . "cut\n") ("abrupt" . "abrupt\n")))
        (dolist (nowait '(nil t))
          (par-tls-try (list (car row) nowait)
            (let ((process (if nowait
                               (car (par-tls-connect-nowait "good" (par-tls-parameters)))
                             (let ((process (par-tls-connect "good")))
                               (gnutls-boot process 'gnutls-x509pki (par-tls-parameters))
                               process))))
              (unwind-protect
                  (let ((answer (par-tls-exchange
                                 process
                                 (if (equal (car row) "size")
                                     (concat (cdr row) (make-string 1000000 ?z))
                                   (cdr row)))))
                    (list (length answer)
                          (if (> (length answer) 100) (secure-hash 'sha256 answer) answer)))
                (par-tls-delete process))))))
      ;; GNU's own Lisp on top.
      (dolist (peer '("good" "expired"))
        (dolist (checks '(nil t))
          (par-tls-try (list 'negotiate peer checks)
            (let ((process (par-tls-connect peer))
                  (gnutls-verify-error checks) (gnutls-log-level 0))
              (unwind-protect
                  (progn
                    (gnutls-negotiate :process process :type 'gnutls-x509pki
                                      :hostname "localhost"
                                      :trustfiles (list (par-tls-file "root.pem")))
                    (gnutls-get-initstage process))
                (par-tls-delete process))))))
      (dolist (peer '("good" "incomplete" "expired" "future" "other" "alone" "old"))
        (par-tls-try (list 'nsm peer)
          (let ((process (par-tls-connect peer)) (questions nil)
                (nsm-settings-file (par-tls-file "nsm.data"))
                (nsm-permanent-host-settings nil) (nsm-temporary-host-settings nil)
                (network-security-level 'medium) (nsm-noninteractive nil))
            (gnutls-boot process 'gnutls-x509pki
                         (par-tls-parameters :verify-error nil
                                             :priority "NORMAL:+VERS-TLS1.1:%COMPAT"))
            (cl-letf (((symbol-function 'nsm-query)
                       (lambda (_host _port _status what problems _message)
                         (push (list what problems) questions)
                         nil))
                      ((symbol-function 'delete-process) #'ignore))
              (let ((accepted (nsm-verify-connection process "localhost" 443)))
                (prin1 (list (and accepted t) questions))
                (terpri)))
            (par-tls-delete process)))))
  (write-region "" nil (par-tls-file "stop") nil 'silent)
  (sleep-for 0.3)
  (delete-directory par-tls-directory t))

;;; par-gnutls-session.el ends here
