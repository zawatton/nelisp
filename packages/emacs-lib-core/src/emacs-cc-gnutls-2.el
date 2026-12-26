;;; emacs-cc-gnutls-2.el --- GnuTLS C primitives: cryptography -*- lexical-binding: t; -*-

;; Ciphers, MACs and digests of GNU Emacs's gnutls.c, over the library that
;; emacs-tls-ffi.el opens.  Copies of keys and texts in C memory are wiped
;; when `emacs-tls-ffi--scope' ends.

(declare-function emacs-tls-ffi--allocate "emacs-tls-ffi" (size))
(declare-function emacs-tls-ffi--bytes "emacs-tls-ffi" (string))
(declare-function emacs-tls-ffi--call "emacs-tls-ffi" (name &optional a b c d e f))
(declare-function emacs-tls-ffi--datum "emacs-tls-ffi" (address size))
(declare-function emacs-tls-ffi--int "emacs-tls-ffi" (name &optional a b c d e f))
(declare-function emacs-tls-ffi--int-wide "emacs-tls-ffi" (name arguments))
(declare-function emacs-tls-ffi--scope "emacs-tls-ffi" (function))
(declare-function emacs-tls-ffi--string-of "emacs-tls-ffi" (name &optional a b))
(declare-function emacs-tls-ffi-strerror "emacs-tls-ffi" (code))
(declare-function ptr-read-bytes "ext:nelisp-runtime" (ptr count))
(declare-function ptr-read-u32 "ext:nelisp-runtime" (ptr offset))
(declare-function ptr-read-u64 "ext:nelisp-runtime" (ptr offset))
(declare-function ptr-write-u64 "ext:nelisp-runtime" (ptr offset value))

;;;; Input data.

(defun emacs-cc-gnutls-2--range (string start end)
  "Return (FROM . TO) for START and END in STRING, as validate_subarray does."
  (let* ((size (length string))
         (check (lambda (value default)
                  (cond ((null value) default)
                        ((not (integerp value))
                         (signal 'wrong-type-argument (list 'integerp value)))
                        ((< value 0) (+ value size))
                        (t value))))
         (from (funcall check start 0))
         (to (funcall check end size)))
    (unless (<= 0 from to size)
      (signal 'args-out-of-range (list string start end)))
    (cons from to)))

(defun emacs-cc-gnutls-2--coding (coding noerror)
  "Return CODING, or raw-text for an invalid one if NOERROR."
  (cond ((coding-system-p coding) coding)
        (noerror 'raw-text)
        (t (signal 'coding-system-error (list coding)))))

(defun emacs-cc-gnutls-2--buffer-coding (start end)
  "Return the coding system for the text from START to END.
This is the choice that extract_data_from_object makes in the current
buffer."
  (or coding-system-for-write
      (let ((coding (and (local-variable-p 'buffer-file-coding-system)
                         buffer-file-coding-system))
            (raw (and (not (and buffer-file-coding-system
                                (local-variable-p 'buffer-file-coding-system)))
                      (not enable-multibyte-characters))))
        (when (and (null coding) buffer-file-name)
          (setq coding (cdr-safe (find-operation-coding-system
                                  'write-region start end buffer-file-name))))
        (unless coding (setq coding buffer-file-coding-system))
        (when (and (not raw) (fboundp select-safe-coding-system-function))
          (setq coding (funcall select-safe-coding-system-function
                                start end coding nil)))
        (if raw 'raw-text coding))))

(defun emacs-cc-gnutls-2--extract (spec)
  "Return (BYTES FROM . TO) for SPEC: GNU's extract_data_from_object.
SPEC is (OBJECT START END CODING-SYSTEM NOERROR), see Info node
`(elisp)Format of GnuTLS Cryptography Inputs'."
  (let* ((object (car spec))
         (part (lambda ()
                 (when (consp spec) (setq spec (cdr spec)))
                 (car-safe spec)))
         (start (funcall part)) (end (funcall part))
         (coding (funcall part)) (noerror (funcall part)))
    (cond
     ((stringp object)
      (unless coding
        (setq coding (if (multibyte-string-p object)
                         (coding-system-priority-list t)
                       'raw-text)))
      (setq coding (emacs-cc-gnutls-2--coding coding noerror))
      (when (multibyte-string-p object)
        (setq object (encode-coding-string object coding t)))
      (cons object (emacs-cc-gnutls-2--range object start end)))
     ((bufferp object)
      (with-current-buffer object
        (let* ((from (or start (point-min))) (to (or end (point-max)))
               (from (if (markerp from) (marker-position from) from))
               (to (if (markerp to) (marker-position to) to)))
          (dolist (position (list from to))
            (unless (integerp position)
              (signal 'wrong-type-argument
                      (list 'integer-or-marker-p position))))
          (when (> from to)
            (setq from (prog1 to (setq to from))))
          (unless (and (<= (point-min) from) (<= to (point-max)))
            (signal 'args-out-of-range (list start end)))
          (setq coding (if coding coding
                         (emacs-cc-gnutls-2--coding
                          (emacs-cc-gnutls-2--buffer-coding from to) noerror)))
          (let ((text (buffer-substring-no-properties from to)))
            (when (multibyte-string-p text)
              (setq text (encode-coding-string text coding t)))
            (cons text (cons 0 (length text)))))))
     ((eq object 'iv-auto)
      (unless (natnump start)
        (error "Without a length, `iv-auto' can't be used; see Elisp manual"))
      (emacs-tls-ffi--scope
       (lambda ()
         (let ((buffer (emacs-tls-ffi--allocate start)))
           ;; 0 is GNUTLS_RND_NONCE.
           (when (< (emacs-tls-ffi--int "gnutls_rnd" 0 buffer start) 0)
             (error "Getting random data"))
           (cons (ptr-read-bytes buffer start) (cons 0 start))))))
     (t (signal 'error (if (consp object)
                           (cons "Invalid object argument" object)
                         (list "Invalid object argument"
                               (or object "nil"))))))))

(defun emacs-cc-gnutls-2--spec (object)
  "Return the input specification for OBJECT."
  (when (or (bufferp object) (stringp object)) (setq object (list object)))
  (unless (consp object) (signal 'wrong-type-argument (list 'consp object)))
  object)

(defun emacs-cc-gnutls-2--wipe (key)
  "Clear the string of the input specification KEY, as GNU does."
  (when (stringp (car key)) (clear-string (car key))))

(defun emacs-cc-gnutls-2--identifier (method alist-function property message)
  "Return (ID . METHOD) for METHOD, which may be given in four ways.
Look a string or symbol up in the value of ALIST-FUNCTION, and take
PROPERTY of a property list.  Signal MESSAGE for an unknown name."
  (when (stringp method)
    (setq method (intern (substring method 0 (string-search "\0" method)))))
  (let ((info (if (symbolp method)
                  (cdr (or (assq method (funcall alist-function))
                           (signal 'error (list message method))))
                method)))
    (when (consp info) (setq info (plist-get info property)))
    (cons (if (and (integerp info) (<= 0 info #xffffffff)) info 0) method)))

;;;; Descriptions.

(defun emacs-cc-gnutls-2--descriptions (list-function name-function describe)
  "Return an alist of the algorithms of C function LIST-FUNCTION.
NAME-FUNCTION names one; DESCRIBE returns the properties for its number,
or nil to leave it out."
  (let ((array (emacs-tls-ffi--call list-function)) (index 0) (result nil) id)
    (while (/= 0 (setq id (ptr-read-u32 array (* 4 index))))
      (let ((name (emacs-tls-ffi--string-of name-function id))
            (properties (funcall describe id)))
        (when (and name properties)
          (push (cons (intern name) properties) result)))
      (setq index (1+ index)))
    result))

(unless (fboundp 'gnutls-ciphers)
  (defun gnutls-ciphers ()
    "Return alist of GnuTLS symmetric cipher descriptions as plists.
The alist key is the cipher name."
    (emacs-cc-gnutls-2--descriptions
     "gnutls_cipher_list" "gnutls_cipher_get_name"
     (lambda (id)
       (let ((tag (emacs-tls-ffi--int "gnutls_cipher_get_tag_size" id)))
         ;; 1 is GNUTLS_CIPHER_NULL.
         (unless (eql id 1)
           (list :cipher-id id
                 :type 'gnutls-symmetric-cipher
                 :cipher-aead-capable (/= tag 0)
                 :cipher-tagsize tag
                 :cipher-blocksize (emacs-tls-ffi--int
                                    "gnutls_cipher_get_block_size" id)
                 :cipher-keysize (emacs-tls-ffi--int
                                  "gnutls_cipher_get_key_size" id)
                 :cipher-ivsize (emacs-tls-ffi--int
                                 "gnutls_cipher_get_iv_size" id))))))))

(unless (fboundp 'gnutls-macs)
  (defun gnutls-macs ()
    "Return alist of GnuTLS mac-algorithm method descriptions as plists.

Use the value of the alist (extract it with `alist-get' for instance)
with `gnutls-hash-mac'.  The alist key is the mac-algorithm method
name."
    (emacs-cc-gnutls-2--descriptions
     "gnutls_mac_list" "gnutls_mac_get_name"
     (lambda (id)
       (list :mac-algorithm-id id
             :type 'gnutls-mac-algorithm
             :mac-algorithm-length (emacs-tls-ffi--int "gnutls_hmac_get_len" id)
             :mac-algorithm-keysize (emacs-tls-ffi--int
                                     "gnutls_mac_get_key_size" id)
             :mac-algorithm-noncesize (emacs-tls-ffi--int
                                       "gnutls_mac_get_nonce_size" id))))))

(unless (fboundp 'gnutls-digests)
  (defun gnutls-digests ()
    "Return alist of GnuTLS digest-algorithm method descriptions as plists.

Use the value of the alist (extract it with `alist-get' for instance)
with `gnutls-hash-digest'.  The alist key is the digest-algorithm
method name."
    (emacs-cc-gnutls-2--descriptions
     "gnutls_digest_list" "gnutls_digest_get_name"
     (lambda (id)
       (list :digest-algorithm-id id
             :type 'gnutls-digest-algorithm
             :digest-algorithm-length
             (emacs-tls-ffi--int "gnutls_hash_get_len" id))))))

;;;; MAC and digest.

(defun emacs-cc-gnutls-2--datum-bytes (data)
  "Copy the selected bytes of DATA to C memory.
DATA is a value of `emacs-cc-gnutls-2--extract'.  Return (ADDRESS . SIZE)."
  (let ((from (cadr data)) (to (cddr data)))
    (cons (emacs-tls-ffi--bytes (substring (car data) from to)) (- to from))))

(unless (fboundp 'gnutls-hash-mac)
  (defun gnutls-hash-mac (hash-method key input)
    "Hash INPUT with HASH-METHOD and KEY into a unibyte string.

Return nil on error.

The KEY can be specified as a buffer or string or in other ways (see
Info node `(elisp)Format of GnuTLS Cryptography Inputs').  The KEY
will be wiped after use if it's a string.

The INPUT can also be specified as a buffer or string or in other
ways.

The alist of MAC algorithms can be obtained with `gnutls-macs'.  The
HASH-METHOD may be a string or symbol matching a key in that alist, or
a plist with the `:mac-algorithm-id' numeric property, or the number
itself."
    (setq input (emacs-cc-gnutls-2--spec input)
          key (emacs-cc-gnutls-2--spec key))
    (let* ((message "GnuTLS MAC-method is invalid or not found")
           (method (emacs-cc-gnutls-2--identifier
                    hash-method 'gnutls-macs :mac-algorithm-id message))
           (id (car method))
           (size (emacs-tls-ffi--int "gnutls_hmac_get_len" id)))
      (when (eql size 0) (signal 'error (list message (cdr method))))
      (emacs-tls-ffi--scope
       (lambda ()
         (let* ((cell (emacs-tls-ffi--allocate 8))
                (output (emacs-tls-ffi--allocate size))
                (fail (lambda (what code)
                        (error "GnuTLS MAC %s %s failed: %s"
                               (emacs-tls-ffi--string-of "gnutls_mac_get_name"
                                                         id)
                               what (emacs-tls-ffi-strerror code))))
                (data (emacs-cc-gnutls-2--datum-bytes
                       (emacs-cc-gnutls-2--extract key)))
                (code (emacs-tls-ffi--int "gnutls_hmac_init" cell id
                                          (car data) (cdr data)))
                handle)
           (when (< code 0) (funcall fail "initialization" code))
           (setq handle (ptr-read-u64 cell 0))
           (unwind-protect
               (progn
                 (setq data (emacs-cc-gnutls-2--datum-bytes
                             (emacs-cc-gnutls-2--extract input))
                       code (emacs-tls-ffi--int "gnutls_hmac" handle
                                                (car data) (cdr data)))
                 (emacs-cc-gnutls-2--wipe key)
                 (when (< code 0) (funcall fail "application" code))
                 (emacs-tls-ffi--call "gnutls_hmac_output" handle output)
                 (ptr-read-bytes output size))
             (emacs-tls-ffi--call "gnutls_hmac_deinit" handle 0))))))))

(unless (fboundp 'gnutls-hash-digest)
  (defun gnutls-hash-digest (digest-method input)
    "Digest INPUT with DIGEST-METHOD into a unibyte string.

Return nil on error.

The INPUT can be specified as a buffer or string or in other
ways (see Info node `(elisp)Format of GnuTLS Cryptography Inputs').

The alist of digest algorithms can be obtained with `gnutls-digests'.
The DIGEST-METHOD may be a string or symbol matching a key in that
alist, or a plist with the `:digest-algorithm-id' numeric property, or
the number itself."
    (setq input (emacs-cc-gnutls-2--spec input))
    (let* ((message "GnuTLS digest-method is invalid or not found")
           (method (emacs-cc-gnutls-2--identifier
                    digest-method 'gnutls-digests :digest-algorithm-id message))
           (id (car method))
           (size (emacs-tls-ffi--int "gnutls_hash_get_len" id)))
      (when (eql size 0) (signal 'error (list message (cdr method))))
      (emacs-tls-ffi--scope
       (lambda ()
         (let* ((cell (emacs-tls-ffi--allocate 8))
                (output (emacs-tls-ffi--allocate size))
                (code (emacs-tls-ffi--int "gnutls_hash_init" cell id))
                handle data)
           (when (< code 0)
             (error "GnuTLS digest initialization failed: %s"
                    (emacs-tls-ffi-strerror code)))
           (setq handle (ptr-read-u64 cell 0))
           (unwind-protect
               (progn
                 (setq data (emacs-cc-gnutls-2--datum-bytes
                             (emacs-cc-gnutls-2--extract input))
                       code (emacs-tls-ffi--int "gnutls_hash" handle
                                                (car data) (cdr data)))
                 (when (< code 0)
                   (error "GnuTLS digest application failed: %s"
                          (emacs-tls-ffi-strerror code)))
                 (emacs-tls-ffi--call "gnutls_hash_output" handle output)
                 (ptr-read-bytes output size))
             (emacs-tls-ffi--call "gnutls_hash_deinit" handle 0))))))))

;;;; Symmetric ciphers.

(defun emacs-cc-gnutls-2--prefix (data)
  "Return the bytes that gnutls_symmetric uses for DATA.
It takes the length of the selected part but always reads from the start
of the object, so START only shortens the text.  That is GNU's behavior."
  (substring (car data) 0 (- (cddr data) (cadr data))))

(defun emacs-cc-gnutls-2--aead (encrypting id name key iv input auth)
  "Encrypt (if ENCRYPTING) or decrypt INPUT with AEAD cipher ID called NAME.
KEY, IV and INPUT are byte strings, AUTH is the primitive's argument."
  (emacs-tls-ffi--scope
   (lambda ()
     (let* ((cell (emacs-tls-ffi--allocate 8))
            (tag-size (emacs-tls-ffi--int "gnutls_cipher_get_tag_size" id))
            (size (+ (length input) tag-size))
            (code (emacs-tls-ffi--int
                   "gnutls_aead_cipher_init" cell id
                   (emacs-tls-ffi--datum (emacs-tls-ffi--bytes key)
                                         (length key))))
            handle)
       (when (< code 0)
         (error "GnuTLS AEAD cipher %s/%s initialization failed: %s" name
                (if encrypting "encrypt" "decrypt")
                (emacs-tls-ffi-strerror code)))
       (setq handle (ptr-read-u64 cell 0))
       (unwind-protect
           (let ((auth (if auth
                           (emacs-cc-gnutls-2--prefix
                            (emacs-cc-gnutls-2--extract
                             (emacs-cc-gnutls-2--spec auth)))
                         nil))
                 (output (emacs-tls-ffi--allocate size)))
             (ptr-write-u64 cell 0 size)
             (setq code (emacs-tls-ffi--int-wide
                         (if encrypting "gnutls_aead_cipher_encrypt"
                           "gnutls_aead_cipher_decrypt")
                         (list handle (emacs-tls-ffi--bytes iv) (length iv)
                               (if auth (emacs-tls-ffi--bytes auth) 0)
                               (length auth) tag-size
                               (emacs-tls-ffi--bytes input) (length input)
                               output cell)))
             (when (< code 0)
               (error "GnuTLS AEAD cipher %s %s failed: %s" name
                      (if encrypting "encryption" "decryption")
                      (emacs-tls-ffi-strerror code)))
             (ptr-read-bytes output (ptr-read-u64 cell 0)))
         (emacs-tls-ffi--call "gnutls_aead_cipher_deinit" handle))))))

(defun emacs-cc-gnutls-2--block (encrypting id name key iv input wipe)
  "Encrypt (if ENCRYPTING) or decrypt INPUT with cipher ID called NAME.
KEY, IV and INPUT are byte strings.  Call WIPE after the last use of KEY."
  (emacs-tls-ffi--scope
   (lambda ()
     (let* ((cell (emacs-tls-ffi--allocate 8))
            (size (length input))
            (block (emacs-tls-ffi--int "gnutls_cipher_get_block_size" id))
            (description (if encrypting "encrypt" "decrypt"))
            code handle)
       (unless (eql 0 (% size block))
         (error "GnuTLS cipher %s/%s input block length %d is not a multiple of the required %d"
                name description size block))
       (setq code (emacs-tls-ffi--int
                   "gnutls_cipher_init" cell id
                   (emacs-tls-ffi--datum (emacs-tls-ffi--bytes key)
                                         (length key))
                   0))
       (when (< code 0)
         (error "GnuTLS cipher %s/%s initialization failed: %s" name description
                (emacs-tls-ffi-strerror code)))
       (setq handle (ptr-read-u64 cell 0))
       (unwind-protect
           (let ((output (emacs-tls-ffi--allocate size)))
             (emacs-tls-ffi--call "gnutls_cipher_set_iv" handle
                                  (emacs-tls-ffi--bytes iv) (length iv))
             (setq code (emacs-tls-ffi--int
                         (if encrypting "gnutls_cipher_encrypt2"
                           "gnutls_cipher_decrypt2")
                         handle (emacs-tls-ffi--bytes input) size output size))
             (funcall wipe)
             (when (< code 0)
               (error "GnuTLS cipher %s %s failed: %s" name
                      (if encrypting "encryption" "decryption")
                      (emacs-tls-ffi-strerror code)))
             (ptr-read-bytes output size))
         (emacs-tls-ffi--call "gnutls_cipher_deinit" handle))))))

(defun emacs-cc-gnutls-2--symmetric (encrypting cipher key iv input auth)
  "Encrypt (if ENCRYPTING) or decrypt INPUT: gnutls_symmetric.
CIPHER, KEY, IV, INPUT and AUTH are the arguments of the primitives."
  (setq key (emacs-cc-gnutls-2--spec key)
        input (emacs-cc-gnutls-2--spec input)
        iv (emacs-cc-gnutls-2--spec iv))
  (let* ((message "GnuTLS cipher is invalid or not found")
         (method (emacs-cc-gnutls-2--identifier
                  cipher 'gnutls-ciphers :cipher-id message))
         (id (car method))
         (key-size (emacs-tls-ffi--int "gnutls_cipher_get_key_size" id))
         (check (lambda (what bytes size name)
                  (unless (eql (length bytes) size)
                    (error "GnuTLS cipher %s/%s %s length %d is not equal to the required %d"
                           name (if encrypting "encrypt" "decrypt") what
                           (length bytes) size))))
         name key-bytes iv-bytes input-bytes output)
    (when (eql key-size 0) (signal 'error (list message (cdr method))))
    (setq name (emacs-tls-ffi--string-of "gnutls_cipher_get_name" id)
          key-bytes (emacs-cc-gnutls-2--prefix (emacs-cc-gnutls-2--extract key)))
    (unwind-protect
        (progn
          (funcall check "key" key-bytes key-size name)
          (setq iv-bytes (emacs-cc-gnutls-2--prefix
                          (emacs-cc-gnutls-2--extract iv)))
          (funcall check "IV" iv-bytes
                   (emacs-tls-ffi--int "gnutls_cipher_get_iv_size" id) name)
          (setq input-bytes (emacs-cc-gnutls-2--prefix
                             (emacs-cc-gnutls-2--extract input)))
          (if (> (emacs-tls-ffi--int "gnutls_cipher_get_tag_size" id) 0)
              (progn
                (setq output (emacs-cc-gnutls-2--aead
                              encrypting id name key-bytes iv-bytes input-bytes
                              auth))
                (emacs-cc-gnutls-2--wipe key))
            (setq output (emacs-cc-gnutls-2--block
                          encrypting id name key-bytes iv-bytes input-bytes
                          (lambda () (emacs-cc-gnutls-2--wipe key)))))
          (list output iv-bytes))
      ;; The copy, which is not the caller's string.
      (unless (eq key-bytes (car key)) (clear-string key-bytes)))))

(unless (fboundp 'gnutls-symmetric-encrypt)
  (defun gnutls-symmetric-encrypt (cipher key iv input &optional aead-auth)
    "Encrypt INPUT with symmetric CIPHER, KEY+AEAD_AUTH, and IV to a unibyte string.

Return nil on error.

The KEY can be specified as a buffer or string or in other ways (see
Info node `(elisp)Format of GnuTLS Cryptography Inputs').  The KEY
will be wiped after use if it's a string.

The IV and INPUT and the optional AEAD_AUTH can also be specified as a
buffer or string or in other ways.

The alist of symmetric ciphers can be obtained with `gnutls-ciphers'.
The CIPHER may be a string or symbol matching a key in that alist, or
a plist with the :cipher-id numeric property, or the number itself.

AEAD ciphers: these ciphers will have a `gnutls-ciphers' entry with
:cipher-aead-capable set to t.  AEAD_AUTH can be supplied for
these AEAD ciphers, but it may still be omitted (nil) as well."
    (emacs-cc-gnutls-2--symmetric t cipher key iv input aead-auth)))

(unless (fboundp 'gnutls-symmetric-decrypt)
  (defun gnutls-symmetric-decrypt (cipher key iv input &optional aead-auth)
    "Decrypt INPUT with symmetric CIPHER, KEY+AEAD_AUTH, and IV to a unibyte string.

Return nil on error.

The KEY can be specified as a buffer or string or in other ways (see
Info node `(elisp)Format of GnuTLS Cryptography Inputs').  The KEY
will be wiped after use if it's a string.

The IV and INPUT and the optional AEAD_AUTH can also be specified as a
buffer or string or in other ways.

The alist of symmetric ciphers can be obtained with `gnutls-ciphers'.
The CIPHER may be a string or symbol matching a key in that alist, or
a plist with the `:cipher-id' numeric property, or the number itself.

AEAD ciphers: these ciphers will have a `gnutls-ciphers' entry with
:cipher-aead-capable set to t.  AEAD_AUTH can be supplied for
these AEAD ciphers, but it may still be omitted (nil) as well."
    (emacs-cc-gnutls-2--symmetric nil cipher key iv input aead-auth)))

(provide 'emacs-cc-gnutls-2)
