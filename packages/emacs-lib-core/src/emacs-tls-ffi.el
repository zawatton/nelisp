;;; emacs-tls-ffi.el --- verified TLS sessions over GnuTLS -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton + Claude

;; This file is part of nelisp-emacs.

;;; Commentary:

;; The session half of GNU Emacs's gnutls.c for Linux x86-64: GnuTLS is
;; opened on demand (never at load time), and one session belongs to one
;; process object.  The Lisp primitives (`gnutls-boot' and the others) are
;; in emacs-cc-gnutls-1.el; they keep all their state here.
;;
;; INTERFACE FOR THE OWNER OF THE SOCKET
;;
;;   (emacs-tls-ffi-attach PROCESS FD NON-BLOCKING CONTACT) => (READ . WRITE)
;;
;; Tell this layer that PROCESS talks over the connected (or, when
;; NON-BLOCKING, connecting) stream socket FD.  The owner keeps FD and
;; closes it; this layer only puts it into non-blocking mode, as GNU does
;; for every process descriptor.  CONTACT is the property list with the
;; `:host', `:service' and `:tls-parameters' of the connection, by default
;; (process-contact PROCESS t).  Then the caller runs `gnutls-boot' on
;; PROCESS.
;;
;;   (funcall READ MAX)            decrypted bytes (a unibyte string), "" at the
;;                                 end of the stream, nil when it would block
;;   (funcall WRITE STRING START)  number of bytes taken from the unibyte
;;                                 STRING at START; less than asked, or 0,
;;                                 when it would block.  Offer the same rest
;;                                 again when FD is writable
;;
;; Both signal an error unless the handshake AND the verification that
;; `gnutls-boot' was asked for have succeeded, so nothing is ever sent in
;; clear text or to a rejected peer.  Which failures `gnutls-boot' rejects
;; is the caller's `:verify-error', as in GNU; everything it found is in
;; `gnutls-peer-status', where nsm.el reads it.
;;
;;   (emacs-tls-ffi-continue PROCESS)
;;       The TLS part of GNU's wait_reading_process_output for a
;;       non-blocking client.  Call it when FD is connected and then
;;       whenever FD is ready.  Answers `connecting', `connected' or
;;       (failed REASON).  As in GNU it asks `nsm-verify-connection', if
;;       that is defined, before it says `connected'.  After a blocking
;;       `gnutls-boot' that is the job of network-stream.el.
;;   (emacs-tls-ffi-pending PROCESS)
;;       Bytes decrypted already.  poll(2) can't see them, so READ again
;;       while this is positive.
;;   (emacs-tls-ffi-last-error PROCESS)
;;       GnuTLS code of the last failure, 0 for none.  READ answers "" both
;;       for an orderly close (0 here) and for a connection that was cut (-110
;;       between two records, -9 inside one), as GNU does; this tells them
;;       apart.
;;   (gnutls-deinit PROCESS)
;;       Must be called when PROCESS is deactivated, before FD is closed.
;;   (emacs-tls-ffi-close PROCESS)
;;       The same after a best-effort close-notify.
;;
;; `emacs-tls-ffi-set-status-function' receives the (failed MESSAGE) status
;; that GNU stores in a non-blocking process.
;;
;; Not done: GnuTLS's own debug messages.  They need a C function that calls
;; Lisp, which this runtime does not have.  The "(Emacs)" messages of
;; `:loglevel' and `gnutls-log-level' are printed.

;;; Code:

(declare-function nl-ffi-call "ext:nelisp-runtime" (name &rest args))
(declare-function ptr-call "ext:nelisp-runtime" (address a b c d e f))
(declare-function ptr-read-u32 "ext:nelisp-runtime" (ptr offset))
(declare-function ptr-read-u64 "ext:nelisp-runtime" (ptr offset))
(declare-function ptr-write-u64 "ext:nelisp-runtime" (ptr offset value))
(declare-function ptr-read-bytes "ext:nelisp-runtime" (ptr count))
(declare-function ptr-write-bytes "ext:nelisp-runtime" (ptr string))
(declare-function nelisp-portable-syscall "ext:nelisp-runtime"
                  (name a b c d e))
(declare-function nelisp-net-descriptor "nelisp-process-adapter" (proc))
(declare-function nelisp-net-nowait-p "nelisp-process-adapter" (proc))
(declare-function nelisp-net-set-transport "nelisp-process-adapter"
                  (proc transport))
(declare-function nl-ffi-memory-address "nl-ffi-memory" (owner))
(declare-function nl-ffi-memory-cstring "nl-ffi-memory" (bytes))
(declare-function nl-ffi-memory-release "nl-ffi-memory" (owner))
(declare-function nsm-verify-connection "nsm"
                  (process host port &optional save-fingerprint warn-unencrypted))
(declare-function gnutls-boot "emacs-cc-gnutls-1" (proc type proplist))
(declare-function gnutls-errorp "emacs-cc-gnutls-1" (error))
(declare-function gnutls-peer-status "emacs-cc-gnutls-1" (proc))
(declare-function gnutls-peer-status-warning-describe "emacs-cc-gnutls-1"
                  (status-symbol))

(defvar gnutls-log-level)
;; A plain start has not run the C variable defaults; GNU's is 0.
(unless (boundp 'gnutls-log-level)
  (setq gnutls-log-level 0))

(defvar emacs-tls-ffi-library-names '("libgnutls.so.30")
  "Shared object names tried, in order, when GnuTLS is first needed.")

(defvar emacs-tls-ffi-set-status-function nil
  "Function called with PROCESS and a (failed MESSAGE) status, or nil.")

;;;; --- library ------------------------------------------------------------

(defvar emacs-tls-ffi--library nil
  "Vector [PID HANDLE ADDRESSES], or nil before the first use.
PID detects a heap image that was saved by another process.")

(defun emacs-tls-ffi--with-name (name function)
  "Call FUNCTION with the address of a temporary C string NAME."
  (if (eq system-type 'windows-nt)
      (nelisp-net--with-cstring name function)
    (let ((owner (nl-ffi-memory-cstring name)))
      (unwind-protect
          (funcall function (nl-ffi-memory-address owner))
        (nl-ffi-memory-release owner)))))


(defun emacs-tls-ffi--unix-open ()
  "Return the dlopen handle of GnuTLS, or nil."
  (let ((names emacs-tls-ffi-library-names) (handle 0))
    (while (and names (eql handle 0))
      (setq handle
            (condition-case nil
                (emacs-tls-ffi--with-name
                 (car names)
                 ;; RTLD_NOW, local scope.
                 (lambda (name) (or (nl-ffi-call "dlopen" name 2) 0)))
              (nelisp-unsupported-primitive 0)))
      (setq names (cdr names)))
    (and (not (eql handle 0)) handle)))

(defvar emacs-tls-ffi--problem nil
  "Why GnuTLS could not be opened, or nil.")

(defconst emacs-tls-ffi--windows-files
  '("libwinpthread-1.dll" "libz-1.dll" "libzstd.dll" "libbrotlicommon.dll"
    "libbrotlidec.dll" "libbrotlienc.dll" "libgmp-10.dll" "libnettle-9.dll"
    "libhogweed-7.dll" "libtasn1-6.dll" "libffi-8.dll" "libiconv-2.dll"
    "libintl-8.dll" "libunistring-5.dll" "libidn2-0.dll" "libp11-kit-0.dll"
    "libgnutls-30.dll")
  "The DLLs of GnuTLS on Windows, each after those it imports.")
(defun emacs-tls-ffi--windows-symbol (module name)
  "Return the address of NAME in the Windows MODULE, or 0."
  (or (emacs-tls-ffi--with-name
       name (lambda (string) (nl-ffi-call "GetProcAddress" module string)))
      0))

(defun emacs-tls-ffi--utf-16le (string)
  "Encode STRING as UTF-16LE bytes, without a terminator.
A plain start has no `utf-16le' coding system."
  (let (bytes)
    (dolist (char (append string nil))
      (dolist (unit (if (< char #x10000)
                        (list char)
                      (let ((rest (- char #x10000)))
                        (list (+ #xd800 (ash rest -10))
                              (+ #xdc00 (logand rest #x3ff))))))
        (push (logand unit 255) bytes)
        (push (ash unit -8) bytes)))
    (apply #'unibyte-string (nreverse bytes))))

(defun emacs-tls-ffi--windows-load (file &optional flags)
  "Load the DLL FILE with the LoadLibraryExW FLAGS.  Return its module or 0.
FLAGS defaults to 0x900: what FILE imports is looked for beside it and in
the system directory only, so nothing on the search path can stand in."
  (let* ((wide (lambda (string)
                 (concat (emacs-tls-ffi--utf-16le string)
                         (unibyte-string 0))))
         (kernel (emacs-tls-ffi--with-name
                  (funcall wide "kernel32.dll")
                  (lambda (name) (nl-ffi-call "GetModuleHandleW" name))))
         (load (emacs-tls-ffi--windows-symbol kernel "LoadLibraryExW")))
    (emacs-tls-ffi--with-name
     (funcall wide (replace-regexp-in-string "/" "\\\\" file))
     (lambda (name)
       (ptr-call load name 0 (or flags #x900) 0 0 0)))))


(defun emacs-tls-ffi--windows-directory ()
  "Return NELISP_GNUTLS_DIR if it is set and not empty, else our directory."
  (let ((set (getenv "NELISP_GNUTLS_DIR")))
    (expand-file-name
     (if (and set (> (length set) 0)) set invocation-directory))))

(defun emacs-tls-ffi--windows-open ()
  "Return the list of modules which hold what TLS calls, or nil.
The DLLs come from the directory NELISP_GNUTLS_DIR, else from the one of
the running executable; the search path is never used for GnuTLS.  They
are loaded in the order of their imports, so that the first one which is
missing or damaged is the one named."
  (require 'nelisp-process-adapter)
  (let ((directory (emacs-tls-ffi--windows-directory))
        (files emacs-tls-ffi--windows-files)
        (module 0) (ffi nil) (problem nil))
    (while (and files (not problem))
      (let ((file (expand-file-name (car files) directory)))
        (if (not (file-exists-p file))
            (setq problem (concat file " not found"))
          (setq module (emacs-tls-ffi--windows-load file))
          (cond ((eql module 0)
                 (setq problem (concat file " could not be loaded")))
                ((equal (car files) "libffi-8.dll") (setq ffi module)))))
      (setq files (cdr files)))
    (if (not problem)
        (progn
          (setq emacs-tls-ffi--problem nil)
          ;; GnuTLS is the last one; 0x800 is the system directory only.
          (delq 0 (list module ffi
                        (emacs-tls-ffi--windows-load "msvcrt.dll" #x800))))
      (unless (equal problem emacs-tls-ffi--problem)
        (setq emacs-tls-ffi--problem problem)
        (message "GnuTLS not available: %s" problem))
      nil)))



(defun emacs-tls-ffi-library ()
  "Open GnuTLS if necessary.  Return the library vector, or nil."
  (if (and emacs-tls-ffi--library
           (eql (aref emacs-tls-ffi--library 0) (emacs-pid)))
      emacs-tls-ffi--library
    (setq emacs-tls-ffi--library nil)
    (when (and (fboundp 'nl-ffi-call) (fboundp 'ptr-call)
               (fboundp 'ptr-read-bytes) (fboundp 'nelisp-portable-syscall)
               (memq system-type '(gnu/linux windows-nt))
               (string-match-p "\\`x86_64" system-configuration))
      (let ((handle (if (eq system-type 'windows-nt)
                        (emacs-tls-ffi--windows-open)
                      (emacs-tls-ffi--unix-open))))
        (when handle
          (setq emacs-tls-ffi--library
                (vector (emacs-pid) handle
                        (make-hash-table :test 'equal))))))))

(defun emacs-tls-ffi-available-p ()
  "Non-nil when GnuTLS can be used; opens the library."
  (and (emacs-tls-ffi-library) t))

(defun emacs-tls-ffi-address (name)
  "Return the address of C symbol NAME in GnuTLS or its dependencies.
Zero when it does not exist."
  (let ((library (emacs-tls-ffi-library)))
    (unless library
      (error "GnuTLS not available%s"
             (if emacs-tls-ffi--problem
                 (concat ": " emacs-tls-ffi--problem)
               "")))
    (or (gethash name (aref library 2))
        (puthash name
                 (if (eq system-type 'windows-nt)
                     (let ((modules (aref library 1)) (address 0))
                       (while (and modules (eql address 0))
                         (setq address (emacs-tls-ffi--windows-symbol
                                        (car modules) name)
                               modules (cdr modules)))
                       address)
                   (emacs-tls-ffi--with-name
                    name (lambda (string)
                           (nl-ffi-call "dlsym" (aref library 1) string))))
                 (aref library 2)))))

(defun emacs-tls-ffi-call (name &optional a b c d e f)
  "Call C function NAME with up to six words; return the result register."
  (let ((address (emacs-tls-ffi-address name)))
    (when (eql address 0) (error "GnuTLS function %s not available" name))
    (ptr-call address (or a 0) (or b 0) (or c 0) (or d 0) (or e 0) (or f 0))))

(defun emacs-tls-ffi--signed (word)
  "Return the C int in the low half of WORD."
  (let ((value (logand word #xffffffff)))
    (if (> value #x7fffffff) (- value #x100000000) value)))

(defun emacs-tls-ffi--check-memory (code)
  "Signal an error if CODE is GNUTLS_E_MEMORY_ERROR, else return it."
  (if (eql code -25) (error "Memory exhausted in GnuTLS") code))

(defun emacs-tls-ffi-int (name &optional a b c d e f)
  "Call C function NAME, which returns an int."
  (emacs-tls-ffi--check-memory
   (emacs-tls-ffi--signed (emacs-tls-ffi-call name a b c d e f))))

;;;; --- C memory -----------------------------------------------------------

(defvar emacs-tls-ffi--allocations nil
  "List of (ADDRESS . SIZE) that the innermost scope frees.")

(defun emacs-tls-ffi-scope (function)
  "Call FUNCTION; then wipe and free the C memory it allocated."
  (let ((emacs-tls-ffi--allocations nil))
    (unwind-protect
        (funcall function)
      (dolist (entry emacs-tls-ffi--allocations)
        (emacs-tls-ffi-call "gnutls_memset" (car entry) 0 (cdr entry))
        (emacs-tls-ffi-call "free" (car entry))))))

(defun emacs-tls-ffi-allocate (size)
  "Return the address of SIZE zeroed bytes, freed with the scope."
  (let* ((size (max size 1))
         (address (emacs-tls-ffi-call "calloc" size 1)))
    (when (eql address 0) (error "Memory exhausted in GnuTLS"))
    (push (cons address size) emacs-tls-ffi--allocations)
    address))

(defun emacs-tls-ffi-bytes (string)
  "Copy the internal bytes of STRING and a NUL; return the address."
  (let ((address (emacs-tls-ffi-allocate (1+ (string-bytes string)))))
    (ptr-write-bytes address string)
    address))

(defun emacs-tls-ffi-datum (address size)
  "Return the address of a gnutls_datum_t for SIZE bytes at ADDRESS."
  (let ((datum (emacs-tls-ffi-allocate 16)))
    (ptr-write-u64 datum 0 address)
    (ptr-write-u64 datum 8 size)
    datum))

(defun emacs-tls-ffi-c-string (address)
  "Return the C string at ADDRESS as GNU's `build_string' does, or nil."
  (unless (eql address 0)
    (emacs-tls-ffi-lisp-string
     (ptr-read-bytes address (emacs-tls-ffi-call "strlen" address)))))

(defun emacs-tls-ffi-lisp-string (bytes)
  "Return BYTES as a multibyte string if they are non-ASCII valid UTF-8."
  (if (not (string-match-p "[^\0-\177]" bytes))
      bytes
    (let ((text (decode-coding-string bytes 'utf-8-emacs-unix)))
      (if (string-match-p "[\x3fff80-\x3fffff]" text) bytes text))))

(defun emacs-tls-ffi-string-of (name &optional a b)
  "Call C function NAME, which returns a constant string or NULL."
  (emacs-tls-ffi-c-string (emacs-tls-ffi-call name a b)))

(defun emacs-tls-ffi-strerror (code)
  "Return GnuTLS's description of CODE."
  (or (emacs-tls-ffi-string-of "gnutls_strerror" code) "unknown"))

(defun emacs-tls-ffi-sized (name &rest arguments)
  "Call NAME with ARGUMENTS and a buffer of the size it asks for.
Return the bytes it wrote, or nil on failure."
  (emacs-tls-ffi-scope
   (lambda ()
     (let ((size (emacs-tls-ffi-allocate 8)))
       (when (eql (apply #'emacs-tls-ffi-int name
                         (append arguments (list 0 size)))
                  -51)                  ; GNUTLS_E_SHORT_MEMORY_BUFFER
         (let ((buffer (emacs-tls-ffi-allocate (ptr-read-u64 size 0))))
           (when (>= (apply #'emacs-tls-ffi-int name
                            (append arguments (list buffer size)))
                     0)
             (ptr-read-bytes buffer (ptr-read-u64 size 0)))))))))

(defun emacs-tls-ffi-int-wide (name arguments)
  "Call C function NAME, returning int, with any number of word ARGUMENTS.
`ptr-call' carries six; libffi, which p11-kit brings with GnuTLS, the rest."
  (when (eql (emacs-tls-ffi-address "ffi_call") 0)
    (error "GnuTLS function %s needs libffi" name))
  (emacs-tls-ffi-scope
   (lambda ()
     (let* ((count (length arguments))
            (cif (emacs-tls-ffi-allocate 64))
            (types (emacs-tls-ffi-allocate (* 8 count)))
            (values (emacs-tls-ffi-allocate (* 8 count)))
            (pointers (emacs-tls-ffi-allocate (* 8 count)))
            (result (emacs-tls-ffi-allocate 16))
            (index 0))
       (dolist (argument arguments)
         (ptr-write-u64 types (* 8 index)
                        (emacs-tls-ffi-address "ffi_type_uint64"))
         (ptr-write-u64 values (* 8 index) argument)
         (ptr-write-u64 pointers (* 8 index) (+ values (* 8 index)))
         (setq index (1+ index)))
       ;; 2 is FFI_UNIX64, and FFI_GNUW64 on Windows.
       (unless (eql 0 (emacs-tls-ffi-int
                       "ffi_prep_cif" cif 2 count
                       (emacs-tls-ffi-address "ffi_type_sint32") types))
         (error "GnuTLS function %s: ffi_prep_cif failed" name))
       (emacs-tls-ffi-call "ffi_call" cif (emacs-tls-ffi-address name)
                            result pointers)
       (emacs-tls-ffi--check-memory
        (emacs-tls-ffi--signed (ptr-read-u64 result 0)))))))

;;;; --- state of a process ------------------------------------------------

(defvar emacs-tls-ffi--states (make-hash-table :test 'eq :weakness 'key)
  "Table from a process to the table of its gnutls.c fields.
The keys are symbols:
 `fd', `non-blocking', `contact'  from `emacs-tls-ffi-attach'
 `p'                       GNU's gnutls_p
 `verified'                verification finished and accepted the peer
 `stage'                   GNU's gnutls_initstage
 `session', `x509', `anon' C pointers, 0 for none
 `certificates'            list of C pointers, host certificate first
 `verification'            gnutls_certificate_verify_peers2 bits
 `no-host-match'           the certificate is not for the host
 `boot-parameters'         from `gnutls-asynchronous-parameters'
 `parameters'              property list of the last `gnutls-boot'
 `complete', `log-level', `tries', `last-error'")

(defun emacs-tls-ffi--state (process)
  "Return the state table of PROCESS."
  (or (gethash process emacs-tls-ffi--states)
      (let ((state (make-hash-table :test 'eq)))
        (dolist (entry '((fd . -1) (stage . 0) (session . 0) (x509 . 0)
                         (anon . 0) (verification . 0) (log-level . 0)
                         (tries . 0) (last-error . 0)))
          (puthash (car entry) (cdr entry) state))
        (puthash process state emacs-tls-ffi--states))))

(defun emacs-tls-ffi-get (process field)
  "Return FIELD of the TLS state of PROCESS."
  (gethash field (emacs-tls-ffi--state process)))

(defun emacs-tls-ffi-put (process field value)
  "Set FIELD of the TLS state of PROCESS to VALUE and return VALUE."
  (puthash field value (emacs-tls-ffi--state process)))

(defun emacs-tls-ffi-last-error (process)
  "Return the GnuTLS code of the last failure of PROCESS, 0 for none."
  (emacs-tls-ffi-get process 'last-error))

(defun emacs-tls-ffi-log (level maximum text &optional extra)
  "Print TEXT and EXTRA as gnutls.c does if LEVEL is at most MAXIMUM."
  (when (<= level maximum)
    (if extra
        (message "gnutls.c: [%d] (Emacs) %s %s" level text extra)
      (message "gnutls.c: [%d] (Emacs) %s" level text))))

(defun emacs-tls-ffi-boot-error (process format &rest arguments)
  "Report a failure of `gnutls-boot' for PROCESS and return nil.
A blocking client gets a Lisp error, a non-blocking one a failed status."
  (let ((text (apply #'format-message format arguments)))
    (if (not (emacs-tls-ffi-get process 'non-blocking))
        (signal 'error (list text))
      (emacs-tls-ffi-put process 'status (list 'failed text))
      (when emacs-tls-ffi-set-status-function
        (funcall emacs-tls-ffi-set-status-function process
                 (list 'failed text)))
      nil)))

(defun emacs-tls-ffi-make-error (code)
  "Return the Lisp value that GNU's primitives return for CODE."
  (emacs-tls-ffi--check-memory code)
  (cond ((eql code 0) t)
        ((eql code -28) 'gnutls-e-again)
        ((eql code -52) 'gnutls-e-interrupted)
        ((eql code -10) 'gnutls-e-invalid-session)
        (t code)))

(defun emacs-tls-ffi--handle-error (process code)
  "Record and log CODE of PROCESS.  Return non-nil if it is fatal."
  (let ((maximum gnutls-log-level)
        (session (emacs-tls-ffi-get process 'session))
        (text (emacs-tls-ffi-strerror code))
        (fatal (/= 0 (emacs-tls-ffi-int "gnutls_error_is_fatal" code))))
    (when (or fatal (/= code -28)) (emacs-tls-ffi-put process 'last-error code))
    (if fatal
        (emacs-tls-ffi-log (if (eql code -110) 3 1) maximum "fatal error:"
                            text)
      (when (eql code -28) (emacs-tls-ffi-log 3 maximum "retry:" text))
      (emacs-tls-ffi-log 1 maximum "non-fatal error:" text))
    (when (memq code '(-16 -12))        ; warning or fatal alert received
      (emacs-tls-ffi-log
       (if (eql code -12) 0 1) maximum "Received alert: "
       (or (emacs-tls-ffi-string-of
            "gnutls_alert_get_name"
            (emacs-tls-ffi-int "gnutls_alert_get" session))
           "unknown")))
    fatal))

;;;; --- descriptor ----------------------------------------------------------

(defun emacs-tls-ffi--poll (fd events milliseconds)
  "Return the poll(2) result bits for EVENTS (1 input, 4 output) on FD.
Wait at most MILLISECONDS; 0 when nothing happened."
  (emacs-tls-ffi-scope
   (lambda ()
     (max 0 (nelisp-portable-syscall "pollfd" fd events milliseconds
                                     (emacs-tls-ffi-allocate 32) 0)))))

(defun emacs-tls-ffi-attach (process fd &optional non-blocking contact)
  "Make PROCESS use the stream socket FD for TLS; see the Commentary.
NON-BLOCKING means what `:nowait' of `make-network-process' does.
CONTACT describes the connection if `process-contact' does not.
Return (READ . WRITE)."
  (unless (processp process)
    (signal 'wrong-type-argument (list 'processp process)))
  (unless (natnump fd) (signal 'wrong-type-argument (list 'natnump fd)))
  (when (gethash process emacs-tls-ffi--states)
    (emacs-tls-ffi-free process))
  (when (< (nelisp-portable-syscall "nblock" fd 0 0 0 0) 0)
    (error "TLS: descriptor %d is not usable" fd))
  (emacs-tls-ffi-put process 'fd fd)
  (emacs-tls-ffi-put process 'non-blocking (and non-blocking t))
  (emacs-tls-ffi-put process 'contact contact)
  (cons (lambda (max) (emacs-tls-ffi-read process max))
        (lambda (string &optional start)
          (emacs-tls-ffi-write process string start))))

(defun emacs-tls-ffi-adopt (process)
  "If PROCESS is a network process, move its data into this layer.
From here on nothing of it passes in clear text, even if TLS fails."
  (when (and (fboundp 'nelisp--network-process-p)
             (nelisp--network-process-p process))
    (let ((fd (nelisp-net-descriptor process)))
      (when (and (>= fd 0) (not (eql fd (emacs-tls-ffi-get process 'fd))))
        (nelisp-net-set-transport
         process (emacs-tls-ffi-attach process fd
                                       (nelisp-net-nowait-p process)))))))

;;;; --- session --------------------------------------------------------------

(defun emacs-tls-ffi-free-certificates (process)
  "Free the peer certificates of PROCESS."
  (dolist (certificate (emacs-tls-ffi-get process 'certificates))
    (emacs-tls-ffi-call "gnutls_x509_crt_deinit" certificate))
  (emacs-tls-ffi-put process 'certificates nil))

(defun emacs-tls-ffi-free (process)
  "Free all GnuTLS memory of PROCESS, and step back as GNU does."
  (let ((log-level (emacs-tls-ffi-get process 'log-level))
        (x509 (emacs-tls-ffi-get process 'x509))
        (anon (emacs-tls-ffi-get process 'anon))
        (session (emacs-tls-ffi-get process 'session)))
    (emacs-tls-ffi-put process 'verified nil)
    (emacs-tls-ffi-put process 'p nil)
    ;; The session refers to the credentials, so it goes first.
    (unless (eql session 0)
      (emacs-tls-ffi-put process 'session 0)
      (emacs-tls-ffi-call "gnutls_deinit" session)
      (when (>= (emacs-tls-ffi-get process 'stage) 4)
        (emacs-tls-ffi-put process 'stage 3)))
    (unless (eql x509 0)
      (emacs-tls-ffi-log 2 log-level "Deallocating x509 credentials")
      (emacs-tls-ffi-put process 'x509 0)
      (emacs-tls-ffi-call "gnutls_certificate_free_credentials" x509))
    (unless (eql anon 0)
      (emacs-tls-ffi-log 2 log-level "Deallocating anon credentials")
      (emacs-tls-ffi-put process 'anon 0)
      (emacs-tls-ffi-call "gnutls_anon_free_client_credentials" anon))
    (emacs-tls-ffi-free-certificates process)))

(defun emacs-tls-ffi--try-handshake (process)
  "Advance the handshake of PROCESS; return the GnuTLS code.
A blocking client, or one with `:complete-negotiation', waits for the end."
  (let* ((session (emacs-tls-ffi-get process 'session))
         (fd (emacs-tls-ffi-get process 'fd))
         (client (emacs-tls-ffi-get process 'non-blocking))
         (non-blocking (and client
                            (not (emacs-tls-ffi-get process 'complete))))
         (code nil) (done nil))
    (when non-blocking (emacs-tls-ffi-put process 'p t))
    (while (not done)
      ;; GNU maps "still connecting" to EAGAIN in a C callback.  Here
      ;; GnuTLS is not called before poll reports something.
      (setq code (if (and client (>= fd 0)
                          (eql 0 (emacs-tls-ffi--poll fd 5 0)))
                     -28
                   (emacs-tls-ffi-int "gnutls_handshake" session)))
      (cond ((>= code 0) (setq done t))
            ((emacs-tls-ffi--handle-error process code) (setq done t))
            ((and non-blocking (/= code -52)) (setq done t))
            ;; GNU sleeps 10 ms; poll ends early when the peer answers.
            (t (emacs-tls-ffi--poll
                fd (if (eql 0 (emacs-tls-ffi-int
                               "gnutls_record_get_direction" session))
                       1 4)
                10))))
    (emacs-tls-ffi-put process 'stage (if (eql code 0) 9 8))
    code))

(defun emacs-tls-ffi-handshake (process)
  "Give the descriptor of PROCESS to GnuTLS and start the handshake."
  (let ((fd (emacs-tls-ffi-get process 'fd)))
    (emacs-tls-ffi-call "gnutls_transport_set_ptr2"
                         (emacs-tls-ffi-get process 'session) fd fd)
    (emacs-tls-ffi-put process 'stage 7)
    (emacs-tls-ffi--try-handshake process)))

(defun emacs-tls-ffi--import-peers (process)
  "Store the certificates that the peer of PROCESS sent.
Return 0, a GnuTLS error code, or nil if there are none."
  (emacs-tls-ffi-scope
   (lambda ()
     (let* ((count-cell (emacs-tls-ffi-allocate 8))
            (cell (emacs-tls-ffi-allocate 8))
            (list (emacs-tls-ffi-call
                   "gnutls_certificate_get_peers"
                   (emacs-tls-ffi-get process 'session) count-cell))
            (count (ptr-read-u32 count-cell 0))
            (index 0) (code 0) (certificates nil))
       (unless (or (eql list 0) (eql count 0))
         (while (and (< index count) (>= code 0))
           (setq code (emacs-tls-ffi-int "gnutls_x509_crt_init" cell))
           (when (>= code 0)
             (push (ptr-read-u64 cell 0) certificates)
             ;; 0 is GNUTLS_X509_FMT_DER.
             (setq code (emacs-tls-ffi-int
                         "gnutls_x509_crt_import" (car certificates)
                         (+ list (* 16 index)) 0)))
           (setq index (1+ index)))
         (emacs-tls-ffi-put process 'certificates (nreverse certificates))
         (when (< code 0) (emacs-tls-ffi-free-certificates process))
         code)))))

(defun emacs-tls-ffi-verify (process parameters)
  "Check chain and host name of the peer of PROCESS: gnutls_verify_boot.
PARAMETERS nil means those of the process, or of the last `gnutls-boot'."
  (let* ((parameters (or parameters
                         (cdr (plist-get (emacs-tls-ffi--contact process)
                                         :tls-parameters))
                         (emacs-tls-ffi-get process 'parameters)))
         (session (emacs-tls-ffi-get process 'session))
         (log-level (emacs-tls-ffi-get process 'log-level))
         (verify-error (plist-get parameters :verify-error))
         (hostname (plist-get parameters :hostname))
         (code nil) (bits 0))
    (emacs-tls-ffi-put process 'verified nil)
    (cond
     ((not (or (eq verify-error t) (listp verify-error)))
      (emacs-tls-ffi-boot-error
       process "gnutls-boot: invalid :verify_error parameter (not a list)"))
     ((not (stringp hostname))
      (emacs-tls-ffi-boot-error
       process "gnutls-boot: invalid :hostname parameter (not a string)"))
     (t
      (emacs-tls-ffi-scope
       (lambda ()
         (let ((cell (emacs-tls-ffi-allocate 8)))
           (setq code (emacs-tls-ffi-int "gnutls_certificate_verify_peers2"
                                          session cell)
                 bits (ptr-read-u32 cell 0)))))
      (if (< code 0)
          (progn (emacs-tls-ffi-put process 'last-error code)
                 (emacs-tls-ffi-make-error code))
        (emacs-tls-ffi-put process 'verification bits)
        (when (>= log-level 1)
          (dolist (warning (plist-get (gnutls-peer-status process) :warnings))
            (let ((text (gnutls-peer-status-warning-describe warning)))
              (when text
                (emacs-tls-ffi-log 1 log-level "verification:" text)))))
        (cond
         ((and (/= bits 0)
               (or (eq verify-error t) (member :trustfiles verify-error)))
          (emacs-tls-ffi--reject process)
          (emacs-tls-ffi-boot-error
           process "Certificate validation failed %s, verification code %x"
           (emacs-tls-ffi--until-nul hostname) bits))
         (t
          (when (/= bits 0)
            (emacs-tls-ffi-log 1 log-level "certificate validation failed:"
                                hostname))
          (emacs-tls-ffi--verify-host process hostname verify-error))))))))

(defun emacs-tls-ffi--verify-host (process hostname verify-error)
  "Second half of `emacs-tls-ffi-verify': the certificate and HOSTNAME.
VERIFY-ERROR tells whether a mismatch rejects the peer of PROCESS."
  (let ((code 0) (matches t))
    ;; 1 is GNUTLS_CRT_X509, the only type this library still has.
    (when (eql 1 (emacs-tls-ffi-int "gnutls_certificate_type_get"
                                     (emacs-tls-ffi-get process 'session)))
      (setq code (emacs-tls-ffi--import-peers process))
      (when (eql code 0)
        (setq matches
              (/= 0 (emacs-tls-ffi-scope
                     (lambda ()
                       (emacs-tls-ffi-int
                        "gnutls_x509_crt_check_hostname"
                        (car (emacs-tls-ffi-get process 'certificates))
                        (emacs-tls-ffi-bytes hostname))))))
        (unless matches (emacs-tls-ffi-put process 'no-host-match t))))
    (cond
     ((null code)
      (emacs-tls-ffi--reject process)
      (emacs-tls-ffi-boot-error process "No x509 certificate was found\n"))
     ((< code 0) (emacs-tls-ffi-make-error code))
     ((and (not matches)
           (or (eq verify-error t) (member :hostname verify-error)))
      (emacs-tls-ffi--reject process)
      (emacs-tls-ffi-boot-error
       process "The x509 certificate does not match \"%s\""
       (emacs-tls-ffi--until-nul hostname)))
     (t
      (unless matches
        (emacs-tls-ffi-log 1 (emacs-tls-ffi-get process 'log-level)
                            "x509 certificate does not match:" hostname))
      (emacs-tls-ffi-put process 'p t)
      (emacs-tls-ffi-put process 'verified t)
      (emacs-tls-ffi-make-error code)))))

(defun emacs-tls-ffi--reject (process)
  "Do what GNU does with the session of PROCESS after a failed check.
emacs_gnutls_deinit frees it only when gnutls_p was set already."
  (when (emacs-tls-ffi-get process 'p) (emacs-tls-ffi-free process))
  (emacs-tls-ffi-put process 'rejected t))

(defun emacs-tls-ffi--until-nul (string)
  "Return the part of STRING that C sees."
  (substring string 0 (string-search "\0" string)))

(defun emacs-tls-ffi--contact (process)
  "Return the property list that describes the connection of PROCESS."
  (or (emacs-tls-ffi-get process 'contact) (process-contact process t)))

(defun emacs-tls-ffi--ask-nsm (process)
  "Let the Network Security Manager judge the verified peer of PROCESS.
Data can't pass before it has answered."
  (when (fboundp 'nsm-verify-connection)
    (emacs-tls-ffi-put process 'verified nil)
    (let ((contact (emacs-tls-ffi--contact process)))
      (if (and (nsm-verify-connection process (plist-get contact :host)
                                      (plist-get contact :service))
               (/= 0 (emacs-tls-ffi-get process 'session)))
          (emacs-tls-ffi-put process 'verified t)
        (emacs-tls-ffi-free process)
        (emacs-tls-ffi-put
         process 'status
         (list 'failed "The Network Security Manager stopped the connections"))))))

(defun emacs-tls-ffi-continue (process)
  "Start or continue TLS for the non-blocking client PROCESS.
Return `connecting', `connected' or (failed REASON)."
  (let ((parameters (emacs-tls-ffi-get process 'boot-parameters))
        (result nil))
    (emacs-tls-ffi-put process 'status nil)
    (cond
     (parameters
      (emacs-tls-ffi-put process 'boot-parameters nil)
      (setq result (gnutls-boot process (car parameters) (cdr parameters))))
     ((eql (emacs-tls-ffi-get process 'stage) 8)
      (emacs-tls-ffi-put process 'tries
                         (1+ (emacs-tls-ffi-get process 'tries)))
      (setq result (emacs-tls-ffi-make-error
                    (emacs-tls-ffi--try-handshake process)))
      (when (eq result t)
        (setq result (emacs-tls-ffi-verify process nil)))))
    (cond
     ((and result (emacs-tls-ffi-get process 'verified))
      (emacs-tls-ffi--ask-nsm process)
      (if (emacs-tls-ffi-get process 'verified)
          'connected
        (emacs-tls-ffi-get process 'status)))
     ;; The verification failed.  GNU then asks nsm.el, which refuses a
     ;; process that is no longer alive, and this text replaces the reason.
     ;; The handshake may have ended inside `gnutls-boot' or later.
     ((emacs-tls-ffi-get process 'rejected)
      (list 'failed "The Network Security Manager stopped the connections"))
     ((eql (emacs-tls-ffi-get process 'stage) 8)
      (if (and (memq result '(gnutls-e-again gnutls-e-interrupted))
               (<= (emacs-tls-ffi-get process 'tries) 6000))
          'connecting
        ;; GNU would try a fatal handshake 6000 times before it says this.
        (list 'failed "TLS negotiation failed")))
     ;; `gnutls-boot' failed before the handshake.
     (parameters (list 'failed (or result "TLS negotiation failed")))
     (t (list 'failed
              "The Network Security Manager stopped the connections")))))

;;;; --- data -------------------------------------------------------------------

(defun emacs-tls-ffi--ready (process)
  "Return the session of PROCESS, or nil while its handshake is running.
Signal an error if there is no session with an accepted peer."
  (cond ((and (emacs-tls-ffi-get process 'verified)
              (emacs-tls-ffi-get process 'p)
              (eql (emacs-tls-ffi-get process 'stage) 9))
         (emacs-tls-ffi-get process 'session))
        ((and (emacs-tls-ffi-get process 'p)
              (emacs-tls-ffi-get process 'non-blocking)
              (eql (emacs-tls-ffi-get process 'stage) 8))
         nil)
        (t (error "No verified TLS session"))))

(defun emacs-tls-ffi-read (process max)
  "Return at most MAX decrypted bytes from PROCESS.
\"\" means the end of the stream, nil that nothing is there yet."
  (let ((session (emacs-tls-ffi--ready process)))
    (when session
      (emacs-tls-ffi-scope
       (lambda ()
         (let ((buffer (emacs-tls-ffi-allocate max))
               (code (or (emacs-tls-ffi-get process 'deferred) -52))
               (total 0))
           (emacs-tls-ffi-put process 'deferred nil)
           (while (eql code -52)
             (setq code (emacs-tls-ffi-int "gnutls_record_recv"
                                            session buffer max)))
           ;; As GNU's `emacs_gnutls_read', take the records that have
           ;; arrived too: one record a wakeup is slow.  GnuTLS does not
           ;; repeat an error or the end met here, so keep it for the next
           ;; read.
           (when (> code 0)
             (setq total code code 1)
             (while (and (> code 0) (< total max))
               (setq code (emacs-tls-ffi-int "gnutls_record_recv" session
                                              (+ buffer total) (- max total)))
               (if (> code 0)
                   (setq total (+ total code))
                 (cond ((eql code -52) (setq code 1))
                       ((not (eql code -28))
                        (emacs-tls-ffi-put process 'deferred code)))))
             (setq code total))
           (cond ((>= code 0) (ptr-read-bytes buffer code))
                 ((eql code -9)         ; the peer closed the connection
                  (emacs-tls-ffi-put process 'last-error code) "")
                 ((emacs-tls-ffi--handle-error process code) "")
                 (t nil))))))))

(defun emacs-tls-ffi-write (process string &optional start)
  "Send unibyte STRING from START to PROCESS; return the bytes taken."
  (let ((session (emacs-tls-ffi--ready process))
        (string (string-to-unibyte string))
        (position (or start 0))
        (written 0) (code 0))
    (when session
      (while (and (>= code 0) (< position (length string)))
        ;; A bounded copy: a slow peer must not cost a copy of the rest
        ;; of a large string at each call.
        (let ((piece (substring string position
                                (min (length string) (+ position 65536)))))
          (setq code -52)
          (emacs-tls-ffi-scope
           (lambda ()
             (let ((buffer (emacs-tls-ffi-bytes piece)))
               (while (eql code -52)
                 (setq code (emacs-tls-ffi-int "gnutls_record_send" session
                                                buffer (length piece)))))))
          (if (>= code 0)
              (setq position (+ position code) written (+ written code))
            (when (emacs-tls-ffi--handle-error process code)
              (error "TLS write failed: %s"
                     (emacs-tls-ffi-strerror code)))))))
    written))

(defun emacs-tls-ffi-pending (process)
  "Return the number of decrypted bytes waiting for PROCESS."
  (cond ((not (emacs-tls-ffi-get process 'verified)) 0)
        ;; A code kept by `emacs-tls-ffi-read' is also still to be read.
        ((emacs-tls-ffi-get process 'deferred) 1)
        (t (emacs-tls-ffi-call "gnutls_record_check_pending"
                               (emacs-tls-ffi-get process 'session)))))

(defun emacs-tls-ffi-close (process)
  "Send a close-notify if PROCESS can take it, and free its TLS state.
The caller closes the descriptor."
  (when (emacs-tls-ffi-get process 'verified)
    ;; 1 is GNUTLS_SHUT_WR.  The peer's answer is not awaited.
    (emacs-tls-ffi-int "gnutls_bye" (emacs-tls-ffi-get process 'session) 1))
  (emacs-tls-ffi-free process)
  t)

(provide 'emacs-tls-ffi)
;;; emacs-tls-ffi.el ends here
