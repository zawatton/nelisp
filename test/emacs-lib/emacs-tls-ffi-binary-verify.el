;;; emacs-tls-ffi-binary-verify.el --- TLS transport checks on the runtime -*- lexical-binding: t; -*-

;;; Commentary:

;; What par-gnutls-session.el can't compare with GNU: the interface of
;; emacs-tls-ffi.el itself, above all that no data passes without a verified
;; peer.  Run from the repository root on the runtime:
;;
;;   target/nelisp --cold-load-from build/nemacs-runtime.dump --eval \
;;     '(progn (nemacs-runtime-dump-reinit)
;;             (load (expand-file-name
;;                   "test/emacs-lib/emacs-tls-ffi-binary-verify.el")))'
;;
;; The last line is "TLS-VERIFY: PASS N checks" or "TLS-VERIFY: FAIL ...".

;;; Code:

(defvar tls-verify-directory (file-name-as-directory (make-temp-file "tls-verify" t)))
(defvar tls-verify-count 0)
(defvar tls-verify-failures nil)
(defvar tls-verify-descriptors nil)

(defun tls-verify-check (name value)
  (setq tls-verify-count (1+ tls-verify-count))
  (unless value
    (push name tls-verify-failures)
    (princ (format "TLS-VERIFY: failed: %s\n" name))))

(defun tls-verify-port (name)
  (with-temp-buffer
    (insert-file-contents (concat tls-verify-directory "ports"))
    (re-search-forward (concat "^" name " \\([0-9]+\\)$"))
    (string-to-number (match-string 1))))

(defun tls-verify-error (function)
  "Return the message of the error FUNCTION signals, or nil."
  (condition-case err (progn (funcall function) nil)
    (error (error-message-string err))))

(defun tls-verify-parameters (&rest more)
  (append more (list :hostname "localhost" :verify-error t
                     :trustfiles (list (concat tls-verify-directory "root.pem")))))

(defun tls-verify-connect (peer)
  "Return (PROCESS READ . WRITE) for a blocking client of PEER."
  (let ((process (make-pipe-process :name "tls-verify" :noquery t))
        (fd (emacs-network-ffi-client-tcp "127.0.0.1" (tls-verify-port peer))))
    (push fd tls-verify-descriptors)
    (cons process (emacs-tls-ffi-attach process fd))))

(defun tls-verify-connect-nowait (peer &rest more)
  "Return (PROCESS READ . WRITE) for a non-blocking client of PEER."
  (let ((process (make-pipe-process :name "tls-verify" :noquery t))
        (fd (emacs-network-ffi--socket 2 1 0)))
    (push fd tls-verify-descriptors)
    (emacs-network-ffi--set-nonblocking fd)
    (emacs-network-ffi--connect-inet fd "127.0.0.1" (tls-verify-port peer))
    (prog1 (cons process (emacs-tls-ffi-attach process fd t '(:host "localhost" :service 443)))
      (gnutls-asynchronous-parameters
       process (cons 'gnutls-x509pki (apply #'tls-verify-parameters more))))))

(defun tls-verify-finish (process)
  (let ((status 'connecting) (tries 0))
    (while (and (eq status 'connecting) (< tries 1000))
      (setq status (emacs-tls-ffi-continue process) tries (1+ tries))
      (when (eq status 'connecting) (sleep-for 0.005)))
    status))

(defun tls-verify-read-all (read)
  (let ((all "") (data nil) (tries 0))
    (while (and (not (equal data "")) (< tries 5000))
      (setq data (funcall read 4096) tries (1+ tries))
      (if data (setq all (concat all data)) (sleep-for 0.002)))
    (and (equal data "") all)))

(defun tls-verify-run ()
  (set-file-modes tls-verify-directory #o700)
  (call-process "python3" nil 0 nil
                (expand-file-name "../fixtures/par-gnutls-server.py"
                                  (file-name-directory load-file-name))
                (directory-file-name tls-verify-directory))
  (let ((tries 0))
    (while (and (< tries 600) (not (file-exists-p (concat tls-verify-directory "ports"))))
      (setq tries (1+ tries))
      (sleep-for 0.05)))
  ;; No data before the handshake, nor after a rejected or missing one.
  (let* ((client (tls-verify-connect "good")) (process (car client))
         (read (cadr client)) (write (cddr client)))
    (tls-verify-check "read before boot" (tls-verify-error (lambda () (funcall read 10))))
    (tls-verify-check "write before boot" (tls-verify-error (lambda () (funcall write "x"))))
    (tls-verify-check "bad attach" (tls-verify-error (lambda () (emacs-tls-ffi-attach process -1))))
    (tls-verify-check "boot" (eq t (gnutls-boot process 'gnutls-x509pki (tls-verify-parameters))))
    (tls-verify-check "would block" (null (funcall read 10)))
    (tls-verify-check "multibyte write" (tls-verify-error (lambda () (funcall write "日本"))))
    (tls-verify-check "write from start" (= 6 (funcall write "xxhello\n" 2)))
    (tls-verify-check "one byte at a time"
                      (let ((byte nil))
                        (while (null (setq byte (funcall read 1))) (sleep-for 0.002))
                        (and (equal byte "H") (> (emacs-tls-ffi-pending process) 0))))
    (tls-verify-check "rest" (equal "ELLO none localhost\n" (tls-verify-read-all read)))
    (tls-verify-check "orderly close" (eql 0 (emacs-tls-ffi-last-error process)))
    (tls-verify-check "close" (eq t (emacs-tls-ffi-close process)))
    (tls-verify-check "read after close" (tls-verify-error (lambda () (funcall read 10))))
    (tls-verify-check "bye after close"
                      (eq 'gnutls-e-invalid-session (gnutls-bye process nil))))
  (dolist (peer '("expired" "other" "alone" "incomplete" "close-first" "cut-handshake"))
    (let ((client (tls-verify-connect peer)))
      (tls-verify-check
       (concat "rejected " peer)
       (not (eq t (condition-case nil
                      (gnutls-boot (car client) 'gnutls-x509pki (tls-verify-parameters))
                    (error nil)))))
      (tls-verify-check (concat "write after rejection " peer)
                        (tls-verify-error (lambda () (funcall (cddr client) "secret"))))
      (tls-verify-check (concat "read after rejection " peer)
                        (tls-verify-error (lambda () (funcall (cadr client) 10))))
      (tls-verify-check (concat "deinit after rejection " peer)
                        (null (gnutls-deinit (car client))))
      (tls-verify-check (concat "freed after rejection " peer)
                        (eql 0 (emacs-tls-ffi-get (car client) 'session)))))
  ;; The same without blocking.
  (let ((client (tls-verify-connect-nowait "good")) (seen nil))
    (tls-verify-check "nowait connecting" (eq 'connecting (emacs-tls-ffi-continue (car client))))
    (tls-verify-check "nowait write waits" (eql 0 (funcall (cddr client) "early")))
    (tls-verify-check "nowait read waits" (null (funcall (cadr client) 10)))
    (cl-letf (((symbol-function 'nsm-verify-connection)
               (lambda (process host port &rest _)
                 (setq seen (list host port
                                  (tls-verify-error
                                   (lambda () (emacs-tls-ffi-write process "early")))))
                 process)))
      (tls-verify-check "nowait connected" (eq 'connected (tls-verify-finish (car client)))))
    (tls-verify-check "nsm asked first" (and (equal "localhost" (car seen)) (eql 443 (cadr seen))
                                             (nth 2 seen)))
    (tls-verify-check "nowait again" (eq 'connected (emacs-tls-ffi-continue (car client)))))
  (let ((client (tls-verify-connect-nowait "good")))
    (cl-letf (((symbol-function 'nsm-verify-connection) #'ignore))
      (tls-verify-check "nsm refuses" (eq 'failed (car-safe (tls-verify-finish (car client))))))
    (tls-verify-check "write after nsm"
                      (tls-verify-error (lambda () (funcall (cddr client) "secret")))))
  (dolist (peer '(("expired" . "Certificate validation failed localhost, verification code 402")
                  ("other" . "The x509 certificate does not match \"localhost\"")
                  ("clear-text" . "TLS negotiation failed")
                  ("refused" . "TLS negotiation failed")))
    (let* ((client (tls-verify-connect-nowait (car peer))) (seen nil)
           (emacs-tls-ffi-set-status-function (lambda (_process status) (setq seen status)))
           (status (tls-verify-finish (car client))))
      (tls-verify-check (concat "nowait " (car peer)) (equal status (list 'failed (cdr peer))))
      (tls-verify-check (concat "nowait status " (car peer))
                        (or (equal (cdr peer) "TLS negotiation failed") (equal seen status)))
      (tls-verify-check (concat "nowait write " (car peer))
                        (or (member (car peer) '("clear-text" "refused"))
                            (tls-verify-error (lambda () (funcall (cddr client) "secret")))))
      (gnutls-deinit (car client))
      (tls-verify-check (concat "nowait write after deinit " (car peer))
                        (tls-verify-error (lambda () (funcall (cddr client) "secret"))))))
  (let ((client (tls-verify-connect-nowait "mute")))
    (dotimes (_ 20)
      (emacs-tls-ffi-continue (car client))
      (sleep-for 0.002))
    (tls-verify-check "mute peer" (eq 'connecting (emacs-tls-ffi-continue (car client))))
    (gnutls-deinit (car client)))
  (let ((client (tls-verify-connect-nowait "good" :complete-negotiation t)))
    (tls-verify-check "complete negotiation" (eq 'connected (tls-verify-finish (car client)))))
  ;; A cut stream ends like a closed one, but it can be told apart.
  (dolist (entry '(("cut\n" . -9) ("abrupt\n" . -110)))
    (let ((row (car entry))
          (client (tls-verify-connect "good")))
      (gnutls-boot (car client) 'gnutls-x509pki (tls-verify-parameters))
      (funcall (cddr client) row)
      (tls-verify-check (concat "data before " row)
                        (equal "complete\n" (tls-verify-read-all (cadr client))))
      (tls-verify-check (concat "last error " row)
                        (eql (cdr entry) (emacs-tls-ffi-last-error (car client))))))
  ;; A slow peer takes part of the data; the rest is offered again.
  (let* ((client (tls-verify-connect "good")) (partial nil) (start 0) (tries 0)
         (text (concat "size 8000000\n" (make-string 8000000 ?z))))
    (gnutls-boot (car client) 'gnutls-x509pki (tls-verify-parameters))
    (while (and (< start (length text)) (< tries 20000))
      (setq start (+ start (funcall (cddr client) text start)) tries (1+ tries))
      (when (< start (length text)) (setq partial t) (sleep-for 0.002)))
    (tls-verify-check "partial write" (and partial (= start (length text))))
    (tls-verify-check "partial data"
                      (equal (concat (secure-hash 'sha256 (substring text 13)) "\n")
                             (tls-verify-read-all (cadr client)))))
  ;; Booting again on a new descriptor frees the old session.
  (let* ((client (tls-verify-connect "good")) (process (car client)))
    (gnutls-boot process 'gnutls-x509pki (tls-verify-parameters))
    (let ((fd (emacs-network-ffi-client-tcp "127.0.0.1" (tls-verify-port "good"))))
      (push fd tls-verify-descriptors)
      (emacs-tls-ffi-attach process fd))
    (tls-verify-check "attach drops the session"
                      (tls-verify-error (lambda () (funcall (cddr client) "secret"))))
    (tls-verify-check "second boot"
                      (eq t (gnutls-boot process 'gnutls-x509pki (tls-verify-parameters)))))
  ;; Without the library nothing connects and nothing crashes.
  (let ((emacs-tls-ffi--library nil) (emacs-tls-ffi-library-names '("libno-such-gnutls.so"))
        (process (make-pipe-process :name "tls-verify" :noquery t)))
    (tls-verify-check "no library" (null (gnutls-available-p)))
    (tls-verify-check "boot without library"
                      (equal "GnuTLS not available"
                             (tls-verify-error
                              (lambda () (gnutls-boot process 'gnutls-x509pki
                                                      '(:hostname "a"))))))
    (tls-verify-check "digest without library"
                      (equal "GnuTLS not available"
                             (tls-verify-error (lambda () (gnutls-hash-digest 'SHA256 "a")))))))

(unwind-protect
    (condition-case err
        (tls-verify-run)
      (error (tls-verify-check (format "completed: %S" err) nil)))
  (mapc #'emacs-network-ffi--close tls-verify-descriptors)
  (write-region "" nil (concat tls-verify-directory "stop") nil 'silent)
  (sleep-for 0.3)
  (delete-directory tls-verify-directory t))
(princ (if tls-verify-failures
           (format "TLS-VERIFY: FAIL %d of %d checks\n" (length tls-verify-failures) tls-verify-count)
         (format "TLS-VERIFY: PASS %d checks\n" tls-verify-count)))

;;; emacs-tls-ffi-binary-verify.el ends here
