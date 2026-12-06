;;; emacs-tls-ffi.el --- GnuTLS handshake over a socket fd (Doc 06 D1) -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton + Claude

;; This file is part of nelisp-emacs.

;;; Commentary:

;; Doc 06 D1: TLS / `open-network-stream' by driving GnuTLS through the FFI on a
;; connected non-blocking socket fd (the same fds `emacs-network-ffi' produces).
;; Pure-Elisp TLS is out of scope (§1); this is an FFI-boundary item that
;; unblocks HTTPS / smtpmail / nnimap.
;;
;; The dynamic reader supplies GnuTLS entry points through its existing
;; extern table.  The socket compatibility layer supplies owned buffers and
;; bulk copies for the record layer.

;;; Code:

(require 'emacs-network-ffi)

(unless (get 'gnutls-error 'error-conditions)
  (define-error 'gnutls-error "GnuTLS error"))

;;;; --- GnuTLS constants -------------------------------------------------

(defconst emacs-tls-ffi-GNUTLS_CLIENT 2 "gnutls_init flag: client endpoint.")
(defconst emacs-tls-ffi-GNUTLS_NONBLOCK 8 "Use a nonblocking transport.")
(defconst emacs-tls-ffi-GNUTLS_CRD_CERTIFICATE 1 "Certificate credentials type.")
(defconst emacs-tls-ffi-GNUTLS_SHUT_WR 1 "gnutls_bye: send a close notification.")
(defconst emacs-tls-ffi-GNUTLS_E_AGAIN -28 "Non-fatal: retry the operation.")
(defconst emacs-tls-ffi-GNUTLS_E_INTERRUPTED -52 "Non-fatal: interrupted, retry.")

;;;; --- availability + low-level call ------------------------------------

(defun emacs-tls-ffi-available-p ()
  "Return non-nil when the dynamic reader can call GnuTLS."
  (and (fboundp 'ptr-read-bytes) (fboundp 'ptr-write-bytes)
       (fboundp 'nl-ffi-call)
       (ignore-errors
         (let ((version (nl-ffi-call "gnutls_check_version" 0)))
           (and (integerp version) (> version 0))))))

(defun emacs-tls-ffi--call-int (func &rest args)
  "Call GnuTLS FUNC with ARGS and decode its C int result."
  (let ((result (apply #'nl-ffi-call func args)))
    ;; C int results occupy the low 32 bits of the register.
    (- (logand (+ result #x80000000) #xffffffff) #x80000000)))

(defun emacs-tls-ffi--fatal-p (rc)
  "Non-nil when GnuTLS return RC is a fatal (non-retryable) error."
  (and (integerp rc) (< rc 0)
       (not (= rc emacs-tls-ffi-GNUTLS_E_AGAIN))
       (not (= rc emacs-tls-ffi-GNUTLS_E_INTERRUPTED))))

;;;; --- handshake / I/O --------------------------------------------------

(defun emacs-tls-ffi--check (code)
  "Signal a GnuTLS error for a negative CODE."
  (when (< code 0)
    (signal 'gnutls-error (list nil code))))

(defun emacs-tls-ffi-handshake (fd &optional max-retries)
  "Perform a GnuTLS client handshake over connected socket FD.
Return a session plist on success, or nil when GnuTLS is unavailable.
MAX-RETRIES bounds the number of readiness waits.  Signal `gnutls-error'
with the GnuTLS result code if setup or negotiation fails."
  (when (emacs-tls-ffi-available-p)
    (let ((out (nl-ffi-malloc 8))
          (retries (or max-retries 100))
          creds session connected)
      (unwind-protect
          (progn
            (emacs-tls-ffi--check
             (emacs-tls-ffi--call-int "gnutls_certificate_allocate_credentials" out))
            (setq creds (ptr-read-u64 out 0))
            (emacs-tls-ffi--check
             (emacs-tls-ffi--call-int "gnutls_init" out
                                      (logior emacs-tls-ffi-GNUTLS_CLIENT
                                              emacs-tls-ffi-GNUTLS_NONBLOCK)))
            (setq session (ptr-read-u64 out 0))
            (emacs-tls-ffi--check
             (emacs-tls-ffi--call-int "gnutls_set_default_priority" session))
            (emacs-tls-ffi--check
             (emacs-tls-ffi--call-int "gnutls_credentials_set" session
                                      emacs-tls-ffi-GNUTLS_CRD_CERTIFICATE creds))
            (nl-ffi-call "gnutls_transport_set_int2" session fd fd)
            (let ((rc (emacs-tls-ffi--call-int "gnutls_handshake" session)))
              (while (and (< rc 0) (not (emacs-tls-ffi--fatal-p rc))
                          (> retries 0))
                (when (= rc emacs-tls-ffi-GNUTLS_E_AGAIN)
                  (nelisp-socket-poll fd nil 100))
                (setq retries (1- retries)
                      rc (emacs-tls-ffi--call-int "gnutls_handshake" session)))
              (emacs-tls-ffi--check rc)
              (setq connected t)
              (list :session session :creds creds :fd fd)))
        (nl-ffi-free out)
        (unless connected
          (emacs-tls-ffi--deinit session creds))))))

(defun emacs-tls-ffi--deinit (session creds)
  "Free a GnuTLS SESSION and its CREDS."
  (when session
    (nl-ffi-call "gnutls_deinit" session))
  (when creds
    (nl-ffi-call "gnutls_certificate_free_credentials" creds)))

(defun emacs-tls-ffi-send (tls str)
  "Encrypt and send STR over TLS.  Return the record send result."
  (when (and (stringp str) (plist-get tls :session) (fboundp 'nl-ffi-malloc))
    (let* ((byte-len (string-bytes str))
           (buf (nl-ffi-malloc (max byte-len 1))))
      (unwind-protect
          (progn
            (nl-ffi-write-bytes buf str)
            (nl-ffi-call "gnutls_record_send"
                         (plist-get tls :session) buf byte-len))
        (nl-ffi-free buf)))))

(defun emacs-tls-ffi-recv (tls max-bytes)
  "Read up to MAX-BYTES from TLS.
Return a string (empty at clean EOF), :would-block on retry, or nil on error."
  (when (and (plist-get tls :session) (fboundp 'nl-ffi-malloc))
    (let ((buf (nl-ffi-malloc (max max-bytes 1))))
      (unwind-protect
          (let ((got (nl-ffi-call "gnutls_record_recv"
                                  (plist-get tls :session) buf max-bytes)))
            (cond
             ((>= got 0) (nl-ffi-read-bytes buf got))
             ((not (emacs-tls-ffi--fatal-p got)) :would-block)))
        (nl-ffi-free buf)))))

(defun emacs-tls-ffi-close (tls)
  "Send close_notify and release TLS, leaving its socket open."
  (let ((session (plist-get tls :session)))
    (when (and session (fboundp 'nl-ffi-call))
      (plist-put tls :session nil)
      (unwind-protect
          (emacs-tls-ffi--call-int "gnutls_bye"
                                   session emacs-tls-ffi-GNUTLS_SHUT_WR)
        (emacs-tls-ffi--deinit session (plist-get tls :creds)))
      t)))

(provide 'emacs-tls-ffi)
;;; emacs-tls-ffi.el ends here
