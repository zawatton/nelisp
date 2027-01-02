;;; par-plain-tls-load.el --- TLS from a plain start, no require -*- lexical-binding: t; -*-
;; Nothing here requires the TLS owner by hand: the autoloads must find it.
;; Uses only files in a temporary directory and a loopback listener.
(require 'network-stream)
(require 'tls)

(let ((dir (make-temp-file "par-tls-" t)))
  (unwind-protect
      (progn
        ;; Make GnuTLS unavailable before anything tries to load it: an empty
        ;; DLL directory on Windows, unknown library names elsewhere.
        (setenv "NELISP_GNUTLS_DIR" dir)
        (defvar emacs-tls-ffi-library-names)
        (setq emacs-tls-ffi-library-names '("libnelisp-no-such-gnutls.so"))

        ;; (a) The entry point is callable without a manual require.
        (prin1 (list 'available (fboundp 'gnutls-available-p)
                     (progn (gnutls-available-p) t)))
        (terpri)

        ;; (b) UTF-16LE, including a character outside the BMP.
        (let ((text (string ?a #x3042 #x1f600)))
          (prin1 (append (if (fboundp 'emacs-tls-ffi--utf-16le)
                             (emacs-tls-ffi--utf-16le text)
                           (encode-coding-string text 'utf-16le))
                         nil))
          (terpri))

        ;; (c) Wildcards work and leave `executable-find' alone.
        (dolist (name '("b.crt" "a.crt" "c.pem"))
          (write-region "x" nil (expand-file-name name dir) nil 'silent))
        (let ((before (symbol-function 'executable-find)))
          (prin1 (mapcar #'file-name-nondirectory
                         (file-expand-wildcards
                          (expand-file-name "*.crt" dir) t)))
          (terpri)
          (prin1 (eq before (symbol-function 'executable-find)))
          (terpri))

        ;; What reading a trust file needs, set once the owner is loaded.
        (prin1 (list (boundp 'file-name-coding-system)
                     (boundp 'default-file-name-coding-system)
                     (boundp 'gnutls-log-level)))
        (terpri)

        ;; (d) Without GnuTLS a TLS request fails and sends nothing.  No
        ;; external TLS program, so that only the built-in path is tested.
        (when (fboundp 'gnutls-boot)
          ;; GNU Emacs has GnuTLS built in, so hide it there.
          (when (subrp (symbol-function 'gnutls-available-p))
            (fset 'gnutls-available-p #'ignore)))
        (setq tls-program nil)
        (let* ((received "")
               (server (make-network-process
                        :name "listener" :server t :host "127.0.0.1"
                        :service t :family 'ipv4 :coding 'binary
                        :filter (lambda (_process string)
                                  (setq received (concat received string)))))
               (port (process-contact server :service))
               (outcome
                (condition-case nil
                    (let ((client (open-network-stream
                                   "client" nil "127.0.0.1" port
                                   :type 'tls :coding 'binary)))
                      (if (not (processp client))
                          (error "No TLS process")
                        (process-send-string client "secret")
                        'connected))
                  (error 'refused))))
          (dotimes (_ 10) (accept-process-output nil 0.05))
          (prin1 (list outcome (length received)))
          (terpri)
          ;; (e) What a TLS client does next: switch its stream to bytes.
          (prin1 (condition-case err
                     (progn (set-process-coding-system server 'binary 'binary)
                            'binary)
                   (error err)))
          (terpri)
          (delete-process server)))
    (delete-directory dir t)))
