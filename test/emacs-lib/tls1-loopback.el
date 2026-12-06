;;; tls1-loopback.el --- Exercise GnuTLS records over loopback -*- lexical-binding: t; -*-
(require 'emacs-network-syscall-shim)
(require 'emacs-tls-ffi)
(unless (emacs-tls-ffi-available-p) (error "GnuTLS unavailable"))
(let ((fd (emacs-network-ffi-client-tcp "127.0.0.1" (string-to-number (getenv "TLS_PORT")))))
  (unless (integerp fd) (error "connect: %S" fd))
  (unwind-protect
      (let ((tls (emacs-tls-ffi-handshake fd)))
        (unless tls (error "handshake failed"))
        (unwind-protect
            (progn
              (unless (= 18 (emacs-tls-ffi-send tls "GET / HTTP/1.0\r\n\r\n"))
                (error "send failed"))
              (let ((bytes 0) (done nil) (reads 0))
                (while (not done)
                  (let ((chunk (emacs-tls-ffi-recv tls 37)))
                    (cond ((eq chunk :would-block) (nelisp-socket-poll fd nil 100))
                          ((not chunk) (error "recv failed"))
                          ((equal chunk "") (setq done t))
                          (t (setq bytes (+ bytes (length chunk)) reads (1+ reads))))))
                (unless (and (> bytes 100) (> reads 2)) (error "short response"))
                (princ (format "TLS smoke: %d bytes in %d reads, clean EOF\n" bytes reads))))
          (emacs-tls-ffi-close tls)))
    (emacs-network-ffi--close fd)))

(let ((fd (emacs-network-ffi-client-tcp "127.0.0.1"
                                        (string-to-number (getenv "TLS_PLAIN_PORT")))))
  (unless (integerp fd) (error "connect: %S" fd))
  (unwind-protect
      (condition-case failure
          (progn
            (emacs-tls-ffi-handshake fd)
            (error "accepted a plaintext peer"))
        (gnutls-error
         (unless (< (nth 2 failure) 0)
           (error "missing GnuTLS result: %S" failure))
         (princ "TLS smoke: plaintext peer rejected\n")))
    (emacs-network-ffi--close fd)))
