;;; emacs-gnutls-cipher.el --- GNU gnutls.c symmetric ciphers over FFI -*- lexical-binding: t -*-

;;; Commentary:

;; `gnutls-ciphers', `gnutls-symmetric-encrypt' and
;; `gnutls-symmetric-decrypt' of GNU Emacs 31.1 gnutls.c, calling the same
;; libgnutls functions through the nl-ffi package.  Inputs follow
;; extract_data_from_object (fns.c).  AEAD ciphers go through the
;; gnutls_cipher_add_auth/gnutls_cipher_tag interface, which covers GCM and
;; ChaCha20-Poly1305; the others signal libgnutls's initialization error.

;;; Code:

(require 'nl-ffi)

(ffi:library "libgnutls.so.30")
(ffi:defun emacs-gnutls-cipher--list-pointer "gnutls_cipher_list" [:pointer])
(ffi:defun emacs-gnutls-cipher--name-pointer "gnutls_cipher_get_name" [:pointer :sint32])
(ffi:defun emacs-gnutls-cipher--block-size "gnutls_cipher_get_block_size" [:sint32 :sint32])
(ffi:defun emacs-gnutls-cipher--key-size "gnutls_cipher_get_key_size" [:sint32 :sint32])
(ffi:defun emacs-gnutls-cipher--iv-size "gnutls_cipher_get_iv_size" [:sint32 :sint32])
(ffi:defun emacs-gnutls-cipher--tag-size "gnutls_cipher_get_tag_size" [:sint32 :sint32])
(ffi:defun emacs-gnutls-cipher--strerror-pointer "gnutls_strerror" [:pointer :sint32])
(ffi:defun emacs-gnutls-cipher--init "gnutls_cipher_init"
  [:sint32 :pointer :sint32 :pointer :pointer])
(ffi:defun emacs-gnutls-cipher--set-iv "gnutls_cipher_set_iv"
  [:void :pointer :pointer :sint64])
(ffi:defun emacs-gnutls-cipher--add-auth "gnutls_cipher_add_auth"
  [:sint32 :pointer :pointer :sint64])
(ffi:defun emacs-gnutls-cipher--encrypt2 "gnutls_cipher_encrypt2"
  [:sint32 :pointer :pointer :sint64 :pointer :sint64])
(ffi:defun emacs-gnutls-cipher--decrypt2 "gnutls_cipher_decrypt2"
  [:sint32 :pointer :pointer :sint64 :pointer :sint64])
(ffi:defun emacs-gnutls-cipher--get-tag "gnutls_cipher_tag"
  [:sint32 :pointer :pointer :sint64])
(ffi:defun emacs-gnutls-cipher--deinit "gnutls_cipher_deinit" [:void :pointer])

(defun emacs-gnutls-cipher--int (value)
  "Return the C `int' held in the low 32 bits of register VALUE."
  (let ((low (logand value #xffffffff)))
    (if (< low #x80000000) low (- low #x100000000))))

(defun emacs-gnutls-cipher--name (id)
  "Return the name of cipher ID, or nil."
  (let ((pointer (emacs-gnutls-cipher--name-pointer id)))
    (and (integerp pointer) (/= pointer 0) (nl-ffi-get-string pointer))))

(defun emacs-gnutls-cipher-list ()
  "Return GNU's `gnutls-ciphers' alist."
  (let ((list (emacs-gnutls-cipher--list-pointer))
        (ciphers nil)
        (id nil)
        (offset 0))
    (while (progn (setq id (ptr-read-u32 (+ list offset) 0))
                  (/= id 0))
      (setq offset (+ offset 4))
      ;; 1 is GNUTLS_CIPHER_NULL.
      (let ((name (and (/= id 1) (emacs-gnutls-cipher--name id))))
        (when name
          (let ((tag (emacs-gnutls-cipher--int (emacs-gnutls-cipher--tag-size id))))
            (push (list (intern name)
                        :cipher-id id
                        :type 'gnutls-symmetric-cipher
                        :cipher-aead-capable (/= tag 0)
                        :cipher-tagsize tag
                        :cipher-blocksize
                        (emacs-gnutls-cipher--int (emacs-gnutls-cipher--block-size id))
                        :cipher-keysize
                        (emacs-gnutls-cipher--int (emacs-gnutls-cipher--key-size id))
                        :cipher-ivsize
                        (emacs-gnutls-cipher--int (emacs-gnutls-cipher--iv-size id)))
                  ciphers)))))
    ciphers))

(defun emacs-gnutls-cipher--string-bytes (object start end coding noerror)
  "Return the bytes of string OBJECT from START to END encoded by CODING."
  (unless coding
    (setq coding (if (multibyte-string-p object)
                     (car (coding-system-priority-list))
                   'raw-text)))
  (unless (coding-system-p coding)
    (if noerror (setq coding 'raw-text)
      (signal 'coding-system-error (list coding))))
  (when (multibyte-string-p object)
    (setq object (encode-coding-string object coding t)))
  (substring object (or start 0) end))

(defun emacs-gnutls-cipher--bytes (spec what)
  "Return the unibyte string SPEC names, for the input called WHAT."
  (let ((object (car-safe spec))
        (start (nth 1 spec))
        (end (nth 2 spec))
        (coding (nth 3 spec))
        (noerror (nth 4 spec)))
    (cond
     ((stringp object)
      (emacs-gnutls-cipher--string-bytes object start end coding noerror))
     ((bufferp object)
      (with-current-buffer object
        (let ((from (if start (if (markerp start) (marker-position start) start)
                      (point-min)))
              (to (if end (if (markerp end) (marker-position end) end)
                    (point-max))))
          (when (> from to) (setq from (prog1 to (setq to from))))
          (unless (and (<= (point-min) from) (<= to (point-max)))
            (signal 'args-out-of-range (list start end)))
          (emacs-gnutls-cipher--string-bytes
           (buffer-substring-no-properties from to) nil nil
           (or coding coding-system-for-write buffer-file-coding-system)
           noerror))))
     ((eq object 'iv-auto)
      (unless (natnump start)
        (error "Without a length, `iv-auto' can't be used; see Elisp manual"))
      (let ((bytes (make-string start 0)) (i 0))
        (while (< i start)
          (aset bytes i (random 256))
          (setq i (1+ i)))
        (apply #'unibyte-string (append bytes nil))))
     (t (error "GnuTLS cipher %s extraction failed" what)))))

(defun emacs-gnutls-cipher--strerror (code)
  "Return libgnutls's description of error CODE."
  (nl-ffi-get-string (emacs-gnutls-cipher--strerror-pointer code)))

(defun emacs-gnutls-cipher-run (encrypting cipher key iv input aead-auth)
  "GNU `gnutls_symmetric': encrypt when ENCRYPTING, else decrypt INPUT.
CIPHER, KEY, IV and AEAD-AUTH are as for `gnutls-symmetric-encrypt'."
  (when (or (bufferp key) (stringp key)) (setq key (list key)))
  (unless (consp key) (signal 'wrong-type-argument (list 'consp key)))
  (when (or (bufferp input) (stringp input)) (setq input (list input)))
  (unless (consp input) (signal 'wrong-type-argument (list 'consp input)))
  (when (or (bufferp iv) (stringp iv)) (setq iv (list iv)))
  (unless (consp iv) (signal 'wrong-type-argument (list 'consp iv)))
  (let ((info nil) (id 0) (desc (if encrypting "encrypt" "decrypt")))
    (when (stringp cipher) (setq cipher (intern cipher)))
    (cond ((symbolp cipher)
           (setq info (assq cipher (gnutls-ciphers)))
           (unless info
             (signal 'error (list "GnuTLS cipher is invalid or not found" cipher)))
           (setq info (cdr info)))
          ((fixnump cipher) (setq id cipher))
          (t (setq info cipher)))
    (when (consp info)
      (let ((v (plist-get info :cipher-id)))
        (when (fixnump v) (setq id v))))
    (let ((key-size (emacs-gnutls-cipher--int (emacs-gnutls-cipher--key-size id))))
      (when (= key-size 0)
        (signal 'error (list "GnuTLS cipher is invalid or not found" cipher)))
      (let* ((name (emacs-gnutls-cipher--name id))
             (kdata (emacs-gnutls-cipher--bytes key "key"))
             (vdata (progn
                      (unless (= (length kdata) key-size)
                        (error "GnuTLS cipher %s/%s key length %d is not equal to the required %d"
                               name desc (length kdata) key-size))
                      (emacs-gnutls-cipher--bytes iv "IV")))
             (iv-size (emacs-gnutls-cipher--int (emacs-gnutls-cipher--iv-size id)))
             (idata (progn
                      (unless (= (length vdata) iv-size)
                        (error "GnuTLS cipher %s/%s IV length %d is not equal to the required %d"
                               name desc (length vdata) iv-size))
                      (emacs-gnutls-cipher--bytes input "input")))
             (tag (emacs-gnutls-cipher--int (emacs-gnutls-cipher--tag-size id)))
             (block (emacs-gnutls-cipher--int (emacs-gnutls-cipher--block-size id))))
        (when (and (= tag 0) (/= (% (length idata) block) 0))
          (error "GnuTLS cipher %s/%s input block length %d is not a multiple of the required %d"
                 name desc (length idata) block))
        (prog1 (emacs-gnutls-cipher--crypt
                encrypting id name kdata vdata idata tag
                (and aead-auth
                     (emacs-gnutls-cipher--bytes
                      (if (consp aead-auth) aead-auth (list aead-auth)) "auth")))
          (when (stringp (car key)) (clear-string (car key))))))))

(defun emacs-gnutls-cipher--crypt (encrypting id name kdata vdata idata tag auth)
  "Run libgnutls cipher ID called NAME; return (OUTPUT IV).
TAG is the authentication tag size, AUTH the additional data."
  (require 'nl-ffi-memory)
  (let* ((keylen (length kdata))
         (ivlen (length vdata))
         (tag-in (if encrypting 0 tag))
         (size (- (length idata) tag-in))
         (authlen (length auth))
         (kind (if (= tag 0) "cipher" "AEAD cipher")))
    (when (< size 0)
      (error "GnuTLS AEAD cipher %s decryption failed: %s"
             name (emacs-gnutls-cipher--strerror -24)))
    ;; Layout: handle, datum, key, IV, auth, tag, input, output.
    (let* ((key-at 24)
           (iv-at (+ key-at keylen))
           (auth-at (+ iv-at ivlen))
           (tag-at (+ auth-at authlen))
           (in-at (+ tag-at tag))
           (out-at (+ in-at size 16))
           (memory (nl-ffi-memory-allocate (+ out-at size 16))))
      (unwind-protect
          (let ((base (nl-ffi-memory-address memory))
                (handle nil)
                (check nil))
            (ptr-write-bytes (+ base key-at) kdata)
            (ptr-write-bytes (+ base iv-at) vdata)
            (when (> authlen 0) (ptr-write-bytes (+ base auth-at) auth))
            (when (> size 0)
              (ptr-write-bytes (+ base in-at) (substring idata 0 size)))
            (ptr-write-u64 base 8 (+ base key-at))
            (ptr-write-u64 base 16 keylen)
            (let ((ret (emacs-gnutls-cipher--int
                        (emacs-gnutls-cipher--init base id (+ base 8) 0))))
              (when (< ret 0)
                (error "GnuTLS %s %s/%s initialization failed: %s"
                       kind name (if encrypting "encrypt" "decrypt")
                       (emacs-gnutls-cipher--strerror ret))))
            (setq handle (ptr-read-u64 base 0))
            (setq check
                  (lambda (ret)
                    (setq ret (emacs-gnutls-cipher--int ret))
                    (when (< ret 0)
                      (error (if encrypting "GnuTLS %s %s encryption failed: %s"
                               "GnuTLS %s %s decryption failed: %s")
                             kind name (emacs-gnutls-cipher--strerror ret)))))
            (unwind-protect
                (progn
                  (emacs-gnutls-cipher--set-iv
                   handle (+ base iv-at) ivlen)
                  (when (> authlen 0)
                    (funcall check (emacs-gnutls-cipher--add-auth
                                    handle (+ base auth-at) authlen)))
                  (when (> size 0)
                    (funcall check (funcall
                                    (if encrypting #'emacs-gnutls-cipher--encrypt2
                                      #'emacs-gnutls-cipher--decrypt2)
                                    handle (+ base in-at) size
                                    (+ base out-at) size)))
                  (when (> tag 0)
                    (funcall check (emacs-gnutls-cipher--get-tag
                                    handle (+ base tag-at) tag))
                    (unless encrypting
                      (unless (equal (ptr-read-bytes (+ base tag-at) tag)
                                     (substring idata size))
                        (funcall check -24))))
                  (let ((output (if (> size 0)
                                    (ptr-read-bytes (+ base out-at) size)
                                  "")))
                    (when (and encrypting (> tag 0))
                      (setq output (concat output
                                           (ptr-read-bytes (+ base tag-at) tag))))
                    (list (string-as-unibyte output) vdata)))
              (emacs-gnutls-cipher--deinit handle)))
        (nl-ffi-memory-release memory)))))

(provide 'emacs-gnutls-cipher)
;;; emacs-gnutls-cipher.el ends here
