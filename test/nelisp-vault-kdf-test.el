;;; nelisp-vault-kdf-test.el --- driver for sha256-raw / PBKDF2 primitives  -*- lexical-binding: t; -*-

;; Run on a standalone binary:  BIN --load test/nelisp-vault-kdf-test.el --
;; Select a group with VAULT_KDF_SECTION (raw, rfc, high, perf, hash,
;; errors); unset or "all" runs every group.  Exit status is 0 iff every
;; selected check passed.

(when (fboundp 'nelisp--sha256-bytes)
(defconst vault-kdf--repo-root
  (expand-file-name ".." (file-name-directory load-file-name)))

(defun vault-kdf--sha256-reference (bytes)
  "Return an independent Lisp SHA-256 digest of BYTES when available."
  (unless (fboundp 'nelisp-hash-sha256)
    (add-to-list 'load-path (expand-file-name "src" vault-kdf--repo-root))
    (add-to-list 'load-path
                 (expand-file-name "packages/nelisp-secure-hash/src"
                                   vault-kdf--repo-root))
    (require 'nelisp-secure-hash))
  (nelisp--secure-hash-hex-to-bytes (nelisp-hash-sha256 bytes)))

(defun vault-kdf--hmac-reference (ipad opad message)
  (vault-kdf--sha256-reference
   (concat opad (vault-kdf--sha256-reference (concat ipad message)))))

(defun vault-kdf--pbkdf2-reference (password salt iterations dklen)
  "Small Lisp PBKDF2-HMAC-SHA256 reference for comparison checks."
  (let* ((key (if (multibyte-string-p password)
                  (encode-coding-string password 'utf-8-unix) password))
         (salt (if (multibyte-string-p salt)
                   (encode-coding-string salt 'utf-8-unix) salt)))
    (when (> (length key) 64)
      (setq key (vault-kdf--sha256-reference key)))
    (let* ((key (concat key (make-string (- 64 (length key)) 0)))
           (ipad (apply #'unibyte-string
                        (mapcar (lambda (b) (logxor b #x36)) (append key nil))))
           (opad (apply #'unibyte-string
                        (mapcar (lambda (b) (logxor b #x5c)) (append key nil))))
           (result (string-make-unibyte "")) (block 1))
      (while (<= block (/ (+ dklen 31) 32))
        (let* ((index (unibyte-string (logand (ash block -24) 255)
                                      (logand (ash block -16) 255)
                                      (logand (ash block -8) 255)
                                      (logand block 255)))
               (u (vault-kdf--hmac-reference ipad opad (concat salt index)))
               (tbytes (append u nil)) (round 1))
          (while (< round iterations)
            (setq u (vault-kdf--hmac-reference ipad opad u))
            (dotimes (i 32)
              (setcar (nthcdr i tbytes) (logxor (nth i tbytes) (aref u i))))
            (setq round (1+ round)))
          (setq result (concat result (apply #'unibyte-string tbytes)))
          (setq block (1+ block))))
      (substring result 0 dklen))))

(defvar vault-kdf--failures 0)
(defvar vault-kdf--section (let ((s (getenv "VAULT_KDF_SECTION"))) (if (or (null s) (equal s "")) "all" s)))

(defun vault-kdf--hex (s)
  (mapconcat (lambda (c) (format "%02x" c)) (append s nil) ""))

(defun vault-kdf--ub (&rest chunks)
  "Concatenate CHUNKS (strings or byte lists) into one unibyte string."
  (let ((bytes nil))
    (dolist (c chunks)
      (setq bytes (append bytes (if (stringp c) (append c nil) c))))
    (apply #'unibyte-string bytes)))

(defun vault-kdf--check (name want got)
  (if (equal want got)
      (princ (format "PASS %s\n" name))
    (setq vault-kdf--failures (1+ vault-kdf--failures))
    (princ (format "FAIL %s\n  want %S\n  got  %S\n" name want got))))

(defun vault-kdf--want-p (section)
  (or (equal vault-kdf--section "all") (equal vault-kdf--section section)))

(defun vault-kdf--raw (s) (vault-kdf--hex (nelisp--sha256-raw s)))
(defun vault-kdf--kdf (p s c n) (vault-kdf--hex (nelisp--pbkdf2-sha256 p s c n)))

(when (vault-kdf--want-p "raw")
  (vault-kdf--check "raw-abc" "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
                    (vault-kdf--raw "abc"))
  (vault-kdf--check "raw-empty" "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
                    (vault-kdf--raw ""))
  (vault-kdf--check "raw-256-bytes" "40aff2e9d2d8922e47afd4648e6967497158785fbd1da870e7110266bf944880"
                    (vault-kdf--raw (apply #'unibyte-string (number-sequence 0 255))))
  (vault-kdf--check "raw-1m-ascii-a"
                    "9bc1b2a288b26af7257a36277ae3816a7d4f16e89c1e7e77d0a5c48bad62b360"
                    (vault-kdf--raw (make-string 1048576 ?a)))
  (vault-kdf--check "raw-result-unibyte" '(t 32)
                    (let ((d (nelisp--sha256-raw "abc")))
                      (list (not (multibyte-string-p d)) (length d))))
  (vault-kdf--check "raw-hex-agrees" (nelisp--sha256 "hello world")
                    (vault-kdf--raw "hello world"))
  (vault-kdf--check "raw-lisp-reference" (vault-kdf--sha256-reference "hello world")
                    (nelisp--sha256-raw "hello world"))
  (vault-kdf--check "raw-multibyte-utf8"
                    (vault-kdf--raw (vault-kdf--ub '(#xe3 #x81 #x82)))
                    (vault-kdf--raw "あ")))

(when (vault-kdf--want-p "rfc")
  (vault-kdf--check "rfc7914-c1"
                    "55ac046e56e3089fec1691c22544b605f94185216dde0465e68b9d57c20dacbc49ca9cccf179b645991664b39d77ef317c71b845b1e30bd509112041d3a19783"
                    (vault-kdf--kdf "passwd" "salt" 1 64))
  (vault-kdf--check "rfc7914-c1-lisp-reference"
                    (vault-kdf--hex (vault-kdf--pbkdf2-reference "passwd" "salt" 1 64))
                    (vault-kdf--kdf "passwd" "salt" 1 64))
  (vault-kdf--check "rfc7914-c80000"
                    "4ddcd8f60b98be21830cee5ef22701f9641a4418d04c0414aeff08876b34ab56a1d425a1225833549adb841b51c9b3176a272bdebba1d078478f62b397f33c8d"
                    (vault-kdf--kdf "Password" "NaCl" 80000 64)))

(when (vault-kdf--want-p "high")
  (let ((long-pw (vault-kdf--ub '(#xc3 #xa9 #xff #x80) (make-string 70 ?p)))
        (salt (vault-kdf--ub '(0 #xfe #x80 #x41 #xff))))
    (vault-kdf--check "high-bytes-long-password"
                      "7b72c799df018e30e7edf88f4746ab0ae275acd3b7271b67f6e875162fda2a038985a011f7071b2668321465219be4a960cfffd55169ce726a9612cea5e5d46b3fd5ba4c3cbb"
                      (vault-kdf--kdf long-pw salt 1000 70)))
  (vault-kdf--check "high-bytes-short"
                    "2e8e67bb013ddee19b428931fbc192bb"
                    (vault-kdf--kdf (vault-kdf--ub "pass" '(#xff)) (vault-kdf--ub "salt" '(#x80)) 2 16))
  (vault-kdf--check "pw-64-bytes" "a32f9fa51acd8ce56a20561b88522cb9cea81d30aaf2e0ee9ba63757aea59c49"
                    (vault-kdf--kdf (make-string 64 ?p) "s" 3 32))
  (vault-kdf--check "pw-65-bytes" "d405b6f818e272891efab98453141bc5ffb71b13922f86d15143654b03fe45ae"
                    (vault-kdf--kdf (make-string 65 ?p) "s" 3 32))
  (vault-kdf--check "salt-100-multiblock"
                    "4a4543de61cd1679424d5b3007d1746c04e28d0beec5b1afd48226c515eb49e6f4c226cb3e01c03603a2f0c367170107324c38044ef36d587471ec81f3c234d0600f96641bbd66a91b62720960ac6e049decaa9545c3463f0ba909558f598f689318f405"
                    (vault-kdf--kdf "pw" (make-string 100 ?a) 5 100))
  (vault-kdf--check "salt-52-pad-boundary"
                    "d382df02747fc739f014e5dba30b5364b47894d65c20d2a41da2306d462827e180c13977e51bf3dd"
                    (vault-kdf--kdf "pw" (make-string 52 ?a) 5 40)))

(when (vault-kdf--want-p "perf")
  (let* ((t0 (float-time))
         (r (vault-kdf--kdf "pw" "salt" 600000 32))
         (dt (- (float-time) t0)))
    (princ (format "perf 600000 iterations: %.2f s\n" dt))
    (vault-kdf--check "perf-600k-value"
                      "c86b4470512980eda8569b4e5fa554530b297570b45ff140f6bc5a340485188b" r)
    (vault-kdf--check "perf-600k-under-10s" t (< dt 10.0))))

(when (vault-kdf--want-p "hash")
  (vault-kdf--check "secure-hash-binary-fast-path"
                    (nelisp--sha256-raw "abc")
                    (secure-hash 'sha256 "abc" nil nil t))
  (vault-kdf--check "secure-hash-binary-literal"
                    "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
                    (vault-kdf--hex (secure-hash 'sha256 "abc" nil nil t)))
  (vault-kdf--check "secure-hash-hex-unchanged"
                    "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
                    (secure-hash 'sha256 "abc")))

(when (vault-kdf--want-p "errors")
  (vault-kdf--check "err-nonstring-pw" 'wrong-type-argument
                    (condition-case e (nelisp--pbkdf2-sha256 'x "s" 1 32) (error (car e))))
  (vault-kdf--check "err-nonstring-salt" 'wrong-type-argument
                    (condition-case e (nelisp--pbkdf2-sha256 "p" 5 1 32) (error (car e))))
  (vault-kdf--check "err-nonstring-raw" 'wrong-type-argument
                    (condition-case e (nelisp--sha256-raw 5) (error (car e))))
  (vault-kdf--check "err-iter-0" 'args-out-of-range
                    (condition-case e (nelisp--pbkdf2-sha256 "p" "s" 0 32) (error (car e))))
  (vault-kdf--check "err-dklen-0" 'args-out-of-range
                    (condition-case e (nelisp--pbkdf2-sha256 "p" "s" 1 0) (error (car e))))
  (vault-kdf--check "err-dklen-1025" 'args-out-of-range
                    (condition-case e (nelisp--pbkdf2-sha256 "p" "s" 1 1025) (error (car e))))
  (vault-kdf--check "dklen-1024-ok" 1024
                    (length (nelisp--pbkdf2-sha256 "p" "s" 1 1024))))

(princ (format "vault-kdf: %d failure(s) in section %s\n" vault-kdf--failures vault-kdf--section))
(kill-emacs (if (= vault-kdf--failures 0) 0 1))
)
;;; nelisp-vault-kdf-test.el ends here
