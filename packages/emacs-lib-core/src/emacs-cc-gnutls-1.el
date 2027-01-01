;;; emacs-cc-gnutls-1.el --- GnuTLS C primitives: connections -*- lexical-binding: t; -*-

;; The primitives of GNU Emacs's gnutls.c that work on a process, an error
;; code or a certificate.  emacs-tls-ffi.el opens the library and holds the
;; state of each process; emacs-cc-gnutls-2.el has the cryptography.
;;
;; Known differences from GNU, all on purpose:
;; - GnuTLS's own debug messages are not shown (see emacs-tls-ffi.el).
;; - `gnutls-bye' without a session returns `gnutls-e-invalid-session';
;;   GNU passes a null pointer to the library.
;; - `gnutls-deinit' also frees the session of a failed blocking
;;   `gnutls-boot', which GNU leaks.  The return value is GNU's.

(declare-function emacs-tls-ffi-adopt "emacs-tls-ffi" (process))
(declare-function emacs-tls-ffi-address "emacs-tls-ffi" (name))
(declare-function emacs-tls-ffi-allocate "emacs-tls-ffi" (size))
(declare-function emacs-tls-ffi-boot-error "emacs-tls-ffi"
                  (process format &rest arguments))
(declare-function emacs-tls-ffi-bytes "emacs-tls-ffi" (string))
(declare-function emacs-tls-ffi-c-string "emacs-tls-ffi" (address))
(declare-function emacs-tls-ffi-call "emacs-tls-ffi" (name &optional a b c d e f))
(declare-function emacs-tls-ffi-datum "emacs-tls-ffi" (address size))
(declare-function emacs-tls-ffi-free "emacs-tls-ffi" (process))
(declare-function emacs-tls-ffi-free-certificates "emacs-tls-ffi" (process))
(declare-function emacs-tls-ffi-handshake "emacs-tls-ffi" (process))
(declare-function emacs-tls-ffi-int "emacs-tls-ffi" (name &optional a b c d e f))
(declare-function emacs-tls-ffi-library "emacs-tls-ffi" ())
(declare-function emacs-tls-ffi-lisp-string "emacs-tls-ffi" (bytes))
(declare-function emacs-tls-ffi-log "emacs-tls-ffi"
                  (level maximum text &optional extra))
(declare-function emacs-tls-ffi-make-error "emacs-tls-ffi" (code))
(declare-function emacs-tls-ffi-scope "emacs-tls-ffi" (function))
(declare-function emacs-tls-ffi-sized "emacs-tls-ffi" (name &rest arguments))
(declare-function emacs-tls-ffi-string-of "emacs-tls-ffi" (name &optional a b))
(declare-function emacs-tls-ffi-verify "emacs-tls-ffi" (process parameters))
(declare-function emacs-tls-ffi-available-p "emacs-tls-ffi" ())
(declare-function emacs-tls-ffi-get "emacs-tls-ffi" (process field))
(declare-function emacs-tls-ffi-put "emacs-tls-ffi" (process field value))
(declare-function emacs-tls-ffi-strerror "emacs-tls-ffi" (code))
(declare-function ptr-read-bytes "ext:nelisp-runtime" (ptr count))
(declare-function ptr-read-u32 "ext:nelisp-runtime" (ptr offset))
(declare-function ptr-read-u64 "ext:nelisp-runtime" (ptr offset))

(unless (boundp 'libgnutls-version)
  (defvar libgnutls-version 30803
    "The version of the GnuTLS headers whose constants this file uses.
The version number is encoded as an integer with the major version in
the ten thousands place, minor version in the hundreds, and patch
level in the ones."))

(unless (get 'gnutls-e-again 'gnutls-code)
  (put 'gnutls-e-interrupted 'gnutls-code -52)
  (put 'gnutls-e-again 'gnutls-code -28)
  (put 'gnutls-e-invalid-session 'gnutls-code -10)
  (put 'gnutls-e-not-ready-for-handshake 'gnutls-code -65500))

(defun emacs-cc-gnutls-1--check-process (object)
  "Signal an error unless OBJECT is a process, as CHECK_PROCESS does."
  (unless (processp object)
    (signal 'wrong-type-argument (list 'processp object))))

(defvar emacs-cc-gnutls-1--capabilities nil
  "Cons of the library vector and its capability list.")

(defun emacs-cc-gnutls-1--define-p (name)
  "Non-nil when NAME is missing or only an autoload stub."
  (or (not (fboundp name))
      (autoloadp (symbol-function name))))

;; A plain start reaches this file through an autoload stub for this name.
(when (emacs-cc-gnutls-1--define-p 'gnutls-available-p)
  (defun gnutls-available-p ()
    "Return list of capabilities if GnuTLS is available in this instance of Emacs.

...if supported         : then...
GnuTLS 3 or higher      : the list will contain `gnutls3'.
GnuTLS MACs             : the list will contain `macs'.
GnuTLS digests          : the list will contain `digests'.
GnuTLS symmetric ciphers: the list will contain `ciphers'.
GnuTLS AEAD ciphers     : the list will contain `AEAD-ciphers'.
%DUMBFW                 : the list will contain `ClientHello\\ Padding'.
Any GnuTLS extension with ID up to 100
                        : the list will contain its name."
    (let ((library (emacs-tls-ffi-library)))
      (when library
        (unless (eq library (car emacs-cc-gnutls-1--capabilities))
          (let ((capabilities (list 'macs 'AEAD-ciphers 'ciphers 'digests
                                    'gnutls3 'ClientHello\ Padding 'gnutls))
                (extension 0))
            (while (< extension 100)
              (let ((name (emacs-tls-ffi-string-of "gnutls_ext_get_name"
                                                    extension)))
                (when (and name (not (memq (intern name) capabilities)))
                  (push (intern name) capabilities)))
              (setq extension (1+ extension)))
            (setq emacs-cc-gnutls-1--capabilities (cons library capabilities))))
        (copy-sequence (cdr emacs-cc-gnutls-1--capabilities))))))

;;;; Errors.

(unless (fboundp 'gnutls-errorp)
  (defun gnutls-errorp (error)
    "Return t if ERROR indicates a GnuTLS problem.
ERROR is an integer or a symbol with an integer `gnutls-code' property."
    (not (or (eq error t) (eq error 'gnutls-e-again)))))

(defun emacs-cc-gnutls-1--int-p (object)
  "Non-nil if OBJECT is an integer that fits a C int."
  (and (integerp object) (<= #x-80000000 object #x7fffffff)))

(unless (fboundp 'gnutls-error-fatalp)
  (defun gnutls-error-fatalp (error)
    "Return non-nil if ERROR is fatal.
ERROR is an integer or a symbol with an integer `gnutls-code' property."
    (unless (eq error t)
      (let ((code error))
        (when (symbolp error)
          (setq code (get error 'gnutls-code))
          (unless (numberp code)
            (error "Symbol has no numeric gnutls-code property")))
        (unless (emacs-cc-gnutls-1--int-p code)
          (error "Not an error symbol or code"))
        (/= 0 (emacs-tls-ffi-int "gnutls_error_is_fatal" code))))))

(unless (fboundp 'gnutls-error-string)
  (defun gnutls-error-string (error)
    "Return a description of ERROR.
ERROR is an integer or a symbol with an integer `gnutls-code' property."
    (let ((code (if (symbolp error) (get error 'gnutls-code) error)))
      (cond ((eq error t) "Not an error")
            ((and (symbolp error) (not (numberp code)))
             "Symbol has no numeric gnutls-code property")
            ((not (emacs-cc-gnutls-1--int-p code))
             "Not an error symbol or code")
            (t (emacs-tls-ffi-strerror code))))))

;;;; Connections.

(unless (fboundp 'gnutls-asynchronous-parameters)
  (defun gnutls-asynchronous-parameters (proc params)
    "Mark this process as being a pre-init GnuTLS process.
The second parameter is the list of parameters to feed to gnutls-boot
to finish setting up the connection."
    (emacs-cc-gnutls-1--check-process proc)
    (emacs-tls-ffi-put proc 'boot-parameters params)
    nil))

(unless (fboundp 'gnutls-get-initstage)
  (defun gnutls-get-initstage (proc)
    "Return the GnuTLS init stage of process PROC.
See also `gnutls-boot'."
    (emacs-cc-gnutls-1--check-process proc)
    (emacs-tls-ffi-get proc 'stage)))

(unless (fboundp 'gnutls-deinit)
  (defun gnutls-deinit (proc)
    "Deallocate GnuTLS resources associated with process PROC.
See also `gnutls-boot'."
    (emacs-cc-gnutls-1--check-process proc)
    (if (emacs-tls-ffi-get proc 'p)
        (progn (emacs-tls-ffi-free proc) t)
      (let ((stage (emacs-tls-ffi-get proc 'stage)))
        (emacs-tls-ffi-free proc)
        (emacs-tls-ffi-put proc 'stage stage)
        nil))))

(unless (fboundp 'gnutls-bye)
  (defun gnutls-bye (proc cont)
    "Terminate current GnuTLS connection for process PROC.
The connection should have been initiated using `gnutls-handshake'.

If CONT is not nil the TLS connection gets terminated and further
receives and sends will be disallowed.  If the return value is zero you
may continue using the connection.  If CONT is nil, GnuTLS actually
sends an alert containing a close request and waits for the peer to
reply with the same message.  In order to reuse the connection you
should wait for an EOF from the peer.

This function may also return `gnutls-e-again', or
`gnutls-e-interrupted'."
    (emacs-cc-gnutls-1--check-process proc)
    (let ((session (emacs-tls-ffi-get proc 'session)))
      (emacs-tls-ffi-free-certificates proc)
      (if (eql session 0)
          'gnutls-e-invalid-session
        ;; 0 is GNUTLS_SHUT_RDWR, 1 GNUTLS_SHUT_WR.
        (emacs-tls-ffi-make-error
         (emacs-tls-ffi-int "gnutls_bye" session (if cont 1 0)))))))

(defconst emacs-cc-gnutls-1--key-flags
  '(GNUTLS_PKCS_PLAIN GNUTLS_PKCS_PKCS12_3DES GNUTLS_PKCS_PKCS12_ARCFOUR
    GNUTLS_PKCS_PKCS12_RC2_40 GNUTLS_PKCS_PBES2_3DES GNUTLS_PKCS_PBES2_AES_128
    GNUTLS_PKCS_PBES2_AES_192 GNUTLS_PKCS_PBES2_AES_256
    GNUTLS_PKCS_NULL_PASSWORD GNUTLS_PKCS_PBES2_DES GNUTLS_PKCS_PBES1_DES_MD5
    GNUTLS_PKCS_PBES2_GOST_TC26Z GNUTLS_PKCS_PBES2_GOST_CPA
    GNUTLS_PKCS_PBES2_GOST_CPB GNUTLS_PKCS_PBES2_GOST_CPC
    GNUTLS_PKCS_PBES2_GOST_CPD)
  "Symbols of `:flags'; the position is the number of the C flag's bit.")

(defun emacs-cc-gnutls-1--key-flag-bits (flags)
  "Return the C value for the list FLAGS of `gnutls-boot'."
  (let ((bits 0) (tail flags))
    (while (consp tail)
      (let ((rest (memq (car tail) emacs-cc-gnutls-1--key-flags)))
        (when rest
          (setq bits (logior bits (ash 1 (- (length emacs-cc-gnutls-1--key-flags)
                                            (length rest)))))))
      (setq tail (cdr tail)))
    bits))

;; A plain start has not run the C variable defaults for these two.
(defvar file-name-coding-system)
(defvar default-file-name-coding-system)
(unless (boundp 'file-name-coding-system)
  (setq file-name-coding-system nil))
(unless (boundp 'default-file-name-coding-system)
  (setq default-file-name-coding-system 'utf-8-unix))

(defun emacs-cc-gnutls-1--file (name)
  "Return the address of a C string with the encoded file NAME."
  (emacs-tls-ffi-bytes
   (encode-coding-string name (or file-name-coding-system
                                  default-file-name-coding-system 'utf-8)
                         t)))

(defun emacs-cc-gnutls-1--load-files (proc proplist log-level)
  "Give the files of PROPLIST to the X.509 credentials of PROC.
Return nil when all is well, else a list of the value for `gnutls-boot'.
1 is GNUTLS_X509_FMT_PEM."
  (catch 'result
    (let* ((credentials (emacs-tls-ffi-get proc 'x509))
           (check (lambda (code)
                    (when (< code 0)
                      (throw 'result (list (emacs-tls-ffi-make-error code))))))
           (invalid (lambda (text)
                      (when (emacs-tls-ffi-get proc 'p)
                        (emacs-tls-ffi-free proc))
                      (throw 'result
                             (list (emacs-tls-ffi-boot-error proc text)))))
           (code (emacs-tls-ffi-int "gnutls_certificate_set_x509_system_trust"
                                     credentials)))
      (when (< code 0)
        (emacs-tls-ffi-log 4 log-level "setting system trust failed with code "
                            code))
      (dolist (kind '((:trustfiles "setting the trustfile: "
                       "gnutls_certificate_set_x509_trust_file"
                       "Invalid trustfile")
                      (:crlfiles "setting the CRL file: "
                       "gnutls_certificate_set_x509_crl_file"
                       "Invalid CRL file")))
        (let ((tail (plist-get proplist (car kind))))
          (while (consp tail)
            (unless (stringp (car tail)) (funcall invalid (nth 3 kind)))
            (emacs-tls-ffi-log 1 log-level (nth 1 kind) (car tail))
            (funcall check (emacs-tls-ffi-int
                            (nth 2 kind) credentials
                            (emacs-cc-gnutls-1--file (car tail)) 1))
            (setq tail (cdr tail)))))
      (let ((tail (plist-get proplist :keylist))
            (pass (plist-get proplist :pass)))
        (while (consp tail)
          (let ((key (car (car tail))) (certificate (car (cdr (car tail)))))
            (unless (and (stringp key) (stringp certificate))
              (funcall invalid (if (stringp key) "Invalid client cert file"
                                 "Invalid client key file")))
            (emacs-tls-ffi-log 1 log-level "setting the client key file: " key)
            (emacs-tls-ffi-log 1 log-level "setting the client cert file: "
                                certificate)
            (setq key (emacs-cc-gnutls-1--file key)
                  certificate (emacs-cc-gnutls-1--file certificate))
            (funcall
             check
             (if (plist-member proplist :pass)
                 (emacs-tls-ffi-int
                  "gnutls_certificate_set_x509_key_file2"
                  credentials certificate key 1
                  (if (stringp pass) (emacs-tls-ffi-bytes pass) 0)
                  (emacs-cc-gnutls-1--key-flag-bits
                   (plist-get proplist :flags)))
               (emacs-tls-ffi-int "gnutls_certificate_set_x509_key_file"
                                   credentials certificate key 1))))
          (setq tail (cdr tail))))
      nil)))

(defun emacs-cc-gnutls-1--start (proc type proplist hostname log-level)
  "Create the session of PROC and shake hands: the body of `gnutls-boot'.
TYPE and PROPLIST are its arguments, HOSTNAME and LOG-LEVEL come from
PROPLIST.  Return the value of `gnutls-boot'."
  (catch 'done
    (let* ((x509 (eq type 'gnutls-x509pki))
           (field (if x509 'x509 'anon))
           (cell (emacs-tls-ffi-allocate 8))
           (check (lambda (code)
                    (when (< code 0)
                      (throw 'done (emacs-tls-ffi-make-error code)))))
           (priority (plist-get proplist :priority))
           (prime-bits (plist-get proplist :min-prime-bits))
           (flags (plist-get proplist :verify-flags))
           session)
      (emacs-tls-ffi-log 1 log-level "allocating credentials")
      (emacs-tls-ffi-log 2 log-level (if x509 "allocating x509 credentials"
                                        "allocating anon credentials"))
      (funcall check (emacs-tls-ffi-int
                      (if x509 "gnutls_certificate_allocate_credentials"
                        "gnutls_anon_allocate_client_credentials")
                      cell))
      (emacs-tls-ffi-put proc field (ptr-read-u64 cell 0))
      (when x509
        (let ((valid (and (integerp flags) (<= 0 flags #xffffffff))))
          (emacs-tls-ffi-log 2 log-level
                              (cond (valid "setting verification flags")
                                    (flags "ignoring invalid verify-flags")
                                    (t "using default verification flags")))
          (emacs-tls-ffi-call "gnutls_certificate_set_verify_flags"
                               (emacs-tls-ffi-get proc 'x509)
                               (if valid flags 0))))
      (emacs-tls-ffi-put proc 'stage 1)
      (when x509
        (let ((failure (emacs-cc-gnutls-1--load-files proc proplist log-level)))
          (when failure (throw 'done (car failure)))))
      (emacs-tls-ffi-put proc 'stage 2)
      (emacs-tls-ffi-log 1 log-level "gnutls callbacks")
      (emacs-tls-ffi-put proc 'stage 3)
      (emacs-tls-ffi-log 1 log-level "gnutls_init")
      ;; GNUTLS_CLIENT, GNUTLS_NONBLOCK, and GNUTLS_NO_SIGNAL because this
      ;; runtime does not promise to ignore SIGPIPE.
      (funcall check (emacs-tls-ffi-int
                      "gnutls_init" cell
                      (if (emacs-tls-ffi-get proc 'non-blocking) 74 66)))
      (setq session (ptr-read-u64 cell 0))
      (emacs-tls-ffi-put proc 'session session)
      (emacs-tls-ffi-put proc 'stage 4)
      (emacs-tls-ffi-log 1 log-level
                          (if (stringp priority)
                              "got non-default priority string:"
                            "using default priority string:")
                          (if (stringp priority) priority "NORMAL"))
      (emacs-tls-ffi-log 1 log-level "setting the priority string")
      (funcall check (emacs-tls-ffi-int
                      "gnutls_priority_set_direct" session
                      (emacs-tls-ffi-bytes
                       (if (stringp priority) priority "NORMAL"))
                      0))
      (emacs-tls-ffi-put proc 'stage 5)
      (when (fixnump prime-bits)
        (emacs-tls-ffi-call "gnutls_dh_set_prime_bits" session
                             (logand prime-bits #xffffffff)))
      ;; 1 is GNUTLS_CRD_CERTIFICATE, 2 GNUTLS_CRD_ANON.
      (funcall check (emacs-tls-ffi-int
                      "gnutls_credentials_set" session (if x509 1 2)
                      (emacs-tls-ffi-get proc field)))
      (unless (string-match-p "\\`[.:0-9]*\\(?:\0\\|\\'\\)" hostname)
        (let ((name (emacs-tls-ffi-bytes hostname)))
          (funcall check (emacs-tls-ffi-int
                          "gnutls_server_name_set" session 1 name
                          (emacs-tls-ffi-call "strlen" name)))))
      (emacs-tls-ffi-put proc 'complete
                         (and (plist-get proplist :complete-negotiation) t))
      (emacs-tls-ffi-put proc 'stage 6)
      (funcall check (emacs-tls-ffi-handshake proc))
      (emacs-tls-ffi-verify proc proplist))))

(unless (fboundp 'gnutls-boot)
  (defun gnutls-boot (proc type proplist)
    "Initialize GnuTLS client for process PROC with TYPE+PROPLIST.
Currently only client mode is supported.  Return a success/failure
value you can check with `gnutls-errorp'.

TYPE is a symbol, either `gnutls-anon' or `gnutls-x509pki'.
PROPLIST is a property list with the following keys:

:hostname is a string naming the remote host.

:priority is a GnuTLS priority string, defaults to \"NORMAL\".

:trustfiles is a list of PEM-encoded trust files for `gnutls-x509pki'.

:crlfiles is a list of PEM-encoded CRL lists for `gnutls-x509pki'.

:keylist is an alist of PEM-encoded key files and PEM-encoded
certificates for `gnutls-x509pki'.

:callbacks is an alist of callback functions, see below.

:loglevel is the debug level requested from GnuTLS, try 4.

:verify-flags is a bitset as per GnuTLS'
gnutls_certificate_set_verify_flags.

:verify-hostname-error is ignored.  Pass :hostname in :verify-error
instead.

:verify-error is a list of symbols to express verification checks or
t to do all checks.  Currently it can contain `:trustfiles' and
`:hostname' to verify the certificate or the hostname respectively.

:min-prime-bits is the minimum accepted number of bits the client will
accept in Diffie-Hellman key exchange.

:complete-negotiation, if non-nil, will make negotiation complete
before returning even on non-blocking sockets.

:pass, the password of the private key as per GnuTLS'
gnutls_certificate_set_x509_key_file2.  Specify as nil to have a NULL
password.

:flags, a list of symbols relating to :pass, each specifying a flag:
GNUTLS_PKCS_PLAIN, GNUTLS_PKCS_PKCS12_3DES,
GNUTLS_PKCS_PKCS12_ARCFOUR, GNUTLS_PKCS_PKCS12_RC2_40,
GNUTLS_PKCS_PBES2_3DES, GNUTLS_PKCS_PBES2_AES_128,
GNUTLS_PKCS_PBES2_AES_192, GNUTLS_PKCS_PBES2_AES_256,
GNUTLS_PKCS_NULL_PASSWORD, GNUTLS_PKCS_PBES2_DES,
GNUTLS_PKCS_PBES2_DES_MD5, GNUTLS_PKCS_PBES2_GOST_TC26Z,
GNUTLS_PKCS_PBES2_GOST_CPA, GNUTLS_PKCS_PBES2_GOST_CPB,
GNUTLS_PKCS_PBES2_GOST_CPC, GNUTLS_PKCS_PBES2_GOST_CPD.  If not
specified, or if nil, the bitflag with value 0 is used.
Note that some of these are only supported since GnuTLS 3.6.3.

The debug level will be set for this process AND globally for GnuTLS.
So if you set it higher or lower at any point, it affects global
debugging.

Note that the priority is set on the client.  The server does not use
the protocols's priority except for disabling protocols that were not
specified.

Processes must be initialized with this function before other GnuTLS
functions are used.  This function allocates resources which can only
be deallocated by calling `gnutls-deinit' or by calling it again.

The :pass and :flags keys are ignored with old versions of GnuTLS, and
:flags is ignored if :pass is not specified.

The callbacks alist can have a `verify' key, associated with a
verification function (UNUSED).

Each authentication type may need additional information in order to
work.  For X.509 PKI (`gnutls-x509pki'), you probably need at least
one trustfile (usually a CA bundle)."
    (emacs-cc-gnutls-1--check-process proc)
    (unless (symbolp type) (signal 'wrong-type-argument (list 'symbolp type)))
    (unless (listp proplist)
      (signal 'wrong-type-argument (list 'listp proplist)))
    (let ((hostname (plist-get proplist :hostname))
          (level (plist-get proplist :loglevel))
          (log-level 0))
      (emacs-tls-ffi-adopt proc)
      (cond
       ((not (emacs-tls-ffi-available-p))
        (emacs-tls-ffi-boot-error proc "GnuTLS not available"))
       ((not (memq type '(gnutls-x509pki gnutls-anon)))
        (emacs-tls-ffi-boot-error proc "Invalid GnuTLS credential type"))
       ((not (stringp hostname))
        (emacs-tls-ffi-boot-error
         proc "gnutls-boot: invalid :hostname parameter (not a string)"))
       (t
        (when (integerp level)
          (setq log-level level)
          (emacs-tls-ffi-put proc 'log-level level))
        (emacs-tls-ffi-log 1 log-level "connecting to host:" hostname)
        (let ((code (emacs-tls-ffi-int "gnutls_global_init")))
          (if (< code 0)
              (emacs-tls-ffi-make-error code)
            (emacs-tls-ffi-free proc)
            (emacs-tls-ffi-put proc 'stage 0)
            (emacs-tls-ffi-put proc 'tries 0)
            (emacs-tls-ffi-put proc 'last-error 0)
            (emacs-tls-ffi-put proc 'parameters proplist)
            (emacs-tls-ffi-scope
             (lambda ()
               (emacs-cc-gnutls-1--start proc type proplist hostname
                                         log-level))))))))))

;;;; Certificates.

(defun emacs-cc-gnutls-1--hex (bytes prefix)
  "Return PREFIX and BYTES as hexadecimal numbers with colons."
  (concat prefix (mapconcat (lambda (byte) (format "%02x" byte)) bytes ":")))

(defun emacs-cc-gnutls-1--pem (certificate)
  "Return the PEM text of the gnutls_x509_crt_t CERTIFICATE."
  ;; 1 is GNUTLS_X509_FMT_PEM.
  (let ((bytes (emacs-tls-ffi-sized "gnutls_x509_crt_export" certificate 1)))
    (and bytes (emacs-tls-ffi-lisp-string bytes))))

(defun emacs-cc-gnutls-1--key-algorithm (certificate)
  "Return the public key properties of CERTIFICATE."
  (emacs-tls-ffi-scope
   (lambda ()
     (let* ((cell (emacs-tls-ffi-allocate 8))
            (code (emacs-tls-ffi-int "gnutls_x509_crt_get_pk_algorithm"
                                      certificate cell)))
       (when (>= code 0)
         (let ((name (emacs-tls-ffi-string-of "gnutls_pk_algorithm_get_name"
                                               code)))
           (append
            (and name (list :public-key-algorithm name))
            (list :certificate-security-level
                  (emacs-tls-ffi-string-of
                   "gnutls_sec_param_get_name"
                   (emacs-tls-ffi-int "gnutls_pk_bits_to_sec_param" code
                                       (ptr-read-u32 cell 0)))))))))))

(defun emacs-cc-gnutls-1--certificate-details (certificate)
  "Return the property list of the gnutls_x509_crt_t CERTIFICATE."
  (let* ((version (emacs-tls-ffi-int "gnutls_x509_crt_get_version" certificate))
         (signature (emacs-tls-ffi-int
                     "gnutls_x509_crt_get_signature_algorithm" certificate))
         (signature-name (and (>= signature 0)
                              (emacs-tls-ffi-string-of "gnutls_sign_get_name"
                                                        signature)))
         (hex (lambda (key prefix name &rest arguments)
                (let ((bytes (apply #'emacs-tls-ffi-sized name certificate
                                    arguments)))
                  (and bytes (list key (emacs-cc-gnutls-1--hex bytes prefix))))))
         (text (lambda (key name)
                 (let ((bytes (emacs-tls-ffi-sized name certificate)))
                   (and bytes (list key (emacs-tls-ffi-lisp-string bytes))))))
         (date (lambda (key name)
                 (list key (format-time-string
                            "%Y-%m-%d" (emacs-tls-ffi-call name certificate)
                            t)))))
    (append
     (and (>= version 0) (list :version version))
     (funcall hex :serial-number "" "gnutls_x509_crt_get_serial")
     (funcall text :issuer "gnutls_x509_crt_get_issuer_dn")
     (funcall date :valid-from "gnutls_x509_crt_get_activation_time")
     (funcall date :valid-to "gnutls_x509_crt_get_expiration_time")
     (funcall text :subject "gnutls_x509_crt_get_dn")
     (emacs-cc-gnutls-1--key-algorithm certificate)
     (funcall text :issuer-unique-id "gnutls_x509_crt_get_issuer_unique_id")
     (funcall text :subject-unique-id "gnutls_x509_crt_get_subject_unique_id")
     (and signature-name (list :signature-algorithm signature-name))
     ;; 0 is SHA-1 for a key and 1 GNUTLS_KEYID_USE_SHA256; 3 is
     ;; GNUTLS_DIG_SHA1.
     (funcall hex :public-key-id "sha1:" "gnutls_x509_crt_get_key_id" 0)
     (funcall hex :public-key-id-sha256 "sha256:" "gnutls_x509_crt_get_key_id" 1)
     (funcall hex :certificate-id "sha1:" "gnutls_x509_crt_get_fingerprint" 3)
     (list :pem (emacs-cc-gnutls-1--pem certificate)))))

(unless (fboundp 'gnutls-format-certificate)
  (defun gnutls-format-certificate (cert)
    "Format a X.509 certificate to a string.

Given a PEM-encoded X.509 certificate CERT, returns a human-readable
string representation."
    (unless (stringp cert) (signal 'wrong-type-argument (list 'stringp cert)))
    (emacs-tls-ffi-scope
     (lambda ()
       (let* ((cell (emacs-tls-ffi-allocate 8))
              (check (lambda (code)
                       (when (< code 0)
                         (error "gnutls-format-certificate error: %s"
                                (emacs-tls-ffi-strerror code)))))
              (text (emacs-tls-ffi-bytes cert))
              certificate)
         (funcall check (emacs-tls-ffi-int "gnutls_x509_crt_init" cell))
         (setq certificate (ptr-read-u64 cell 0))
         (unwind-protect
             (let ((out (emacs-tls-ffi-datum 0 0)))
               ;; 1 is GNUTLS_X509_FMT_PEM, 0 GNUTLS_CRT_PRINT_FULL.
               (funcall check
                        (emacs-tls-ffi-int
                         "gnutls_x509_crt_import" certificate
                         (emacs-tls-ffi-datum
                          text (emacs-tls-ffi-call "strlen" text))
                         1))
               (funcall check (emacs-tls-ffi-int "gnutls_x509_crt_print"
                                                  certificate 0 out))
               (unwind-protect
                   (ptr-read-bytes (ptr-read-u64 out 0) (ptr-read-u32 out 8))
                 (emacs-tls-ffi-call "free" (ptr-read-u64 out 0))))
           (emacs-tls-ffi-call "gnutls_x509_crt_deinit" certificate)))))))

(defconst emacs-cc-gnutls-1--warnings
  '((:invalid 1 "certificate could not be verified")
    (:revoked 5 "certificate was revoked (CRL)")
    (:unknown-ca 6 "the certificate was signed by an unknown and therefore untrusted authority")
    (:not-ca 7 "certificate signer is not a CA")
    (:insecure 8 "certificate was signed with an insecure algorithm")
    (:not-activated 9 "certificate is not yet activated")
    (:expired 10 "certificate has expired")
    (:signature-failure 11 "certificate signature could not be verified")
    (:revocation-data-superseded 12
     "certificate revocation data are old and have been superseded")
    (:revocation-data-issued-in-future 15
     "certificate revocation data have a future issue date")
    (:signer-constraints-failure 16
     "certificate signer constraints were violated")
    (:purpose-mismatch 18 "certificate does not match the intended purpose")
    (:missing-ocsp-status 19
     "certificate requires the server to send a OCSP certificate status, but no status was received")
    (:invalid-ocsp-status 20
     "the received OCSP certificate status is invalid")
    (:no-host-match nil "certificate host does not match hostname")
    (:self-signed nil "certificate signer was not found (self-signed)"))
  "Warnings in the order in which GNU looks for them.
Each is (SYMBOL BIT DESCRIPTION); BIT is that of a
gnutls_certificate_status_t.")

(unless (fboundp 'gnutls-peer-status-warning-describe)
  (defun gnutls-peer-status-warning-describe (status-symbol)
    "Describe the warning of a GnuTLS peer status from `gnutls-peer-status'."
    (unless (symbolp status-symbol)
      (signal 'wrong-type-argument (list 'symbolp status-symbol)))
    (let ((text (nth 2 (assq status-symbol emacs-cc-gnutls-1--warnings))))
      (and text (copy-sequence text)))))

(defun emacs-cc-gnutls-1--peer-warnings (proc)
  "Return the `:warnings' list for PROC."
  (let ((bits (emacs-tls-ffi-get proc 'verification))
        (host (car (emacs-tls-ffi-get proc 'certificates)))
        (warnings nil))
    (dolist (entry emacs-cc-gnutls-1--warnings)
      (when (and (nth 1 entry) (/= 0 (logand bits (ash 1 (nth 1 entry)))))
        (push (car entry) warnings)))
    (when (emacs-tls-ffi-get proc 'no-host-match)
      (push :no-host-match warnings))
    (when (and host (/= 0 (emacs-tls-ffi-int "gnutls_x509_crt_check_issuer"
                                              host host)))
      (push :self-signed warnings))
    warnings))

(unless (fboundp 'gnutls-peer-status)
  (defun gnutls-peer-status (proc)
    "Describe GnuTLS peer certificate of PROC and any warnings about it.

The return value is a property list with top-level keys :warnings and
:certificates.

The :warnings entry is a list of symbols whose descriptions can be
obtained with `gnutls-peer-status-warning-describe'.

The :certificates entry is the certificate chain for the connection,
with the host certificate first and intermediary certificates (if any)
following it.  In addition, for backwards compatibility, the host
certificate is also returned as the :certificate entry.

The list in :certificates entry can also include one or more of the
properties of the TLS connection, when applicable, using the following
keys:

  :cipher              a string naming the cipher algorithm, or \"NULL\"

  :compression         a string naming the compression algorithm, or \"NULL\"

  :diffie-hellman-prime-bits
		       the number if bits used in Diffie-Hellman key exchange,
			 an integer

  :encrypt-then-mac    t if encrypt-then-mac negotiation was successful,
                         nil otherwise

  :key-exchange        key exchange algorithm, a string

  :mac                 a string naming the MAC algorithm, or \"NULL\"

  :protocol            TLS protocol version as a string

  :safe-renegotiation  t if safe renegotiation is used, otherwise nil"
    (emacs-cc-gnutls-1--check-process proc)
    (let ((session (emacs-tls-ffi-get proc 'session)))
      ;; After a failed verification GNU has no session either, but its
      ;; stage says so.
      (when (and (eql (emacs-tls-ffi-get proc 'stage) 9) (/= session 0))
        (let* ((warnings (emacs-cc-gnutls-1--peer-warnings proc))
               (certificates
                (mapcar #'emacs-cc-gnutls-1--certificate-details
                        (emacs-tls-ffi-get proc 'certificates)))
               (prime-bits (emacs-tls-ffi-int "gnutls_dh_get_prime_bits"
                                               session))
               (protocol (emacs-tls-ffi-int "gnutls_protocol_get_version"
                                             session))
               (name (lambda (get-name get)
                       (emacs-tls-ffi-string-of
                        get-name (emacs-tls-ffi-int get session))))
               (flag (lambda (get)
                       (/= 0 (logand 255 (emacs-tls-ffi-int get session))))))
          (append
           (and warnings (list :warnings warnings))
           (and certificates (list :certificates certificates
                                   :certificate (car certificates)))
           (and (> prime-bits 0)
                (list :diffie-hellman-prime-bits prime-bits))
           (list :key-exchange (funcall name "gnutls_kx_get_name"
                                        "gnutls_kx_get")
                 :protocol (emacs-tls-ffi-string-of "gnutls_protocol_get_name"
                                                     protocol)
                 :cipher (funcall name "gnutls_cipher_get_name"
                                  "gnutls_cipher_get")
                 :mac (funcall name "gnutls_mac_get_name" "gnutls_mac_get")
                 :encrypt-then-mac (funcall flag "gnutls_session_etm_status"))
           ;; 4 is GNUTLS_TLS1_2.
           (and (<= protocol 4)
                (list :safe-renegotiation
                      (funcall flag "gnutls_safe_renegotiation_status")))))))))

;; Plain-start entry point: (require 'emacs-cc-gnutls-1).
;; Load the FFI memory owner and the GnuTLS API's transport, plus the
;; GNU abbrev library needed by network-stream's dependency chain.
(require 'nl-ffi-memory)
(require 'emacs-tls-ffi)
(require 'abbrev)

(provide 'emacs-cc-gnutls-1)
