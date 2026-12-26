;;; emacs-tls-ffi-test.el --- ERT for the GnuTLS session layer -*- lexical-binding: t; -*-

;;; Commentary:

;; Host Emacs has no `ptr-call', so these tests cover the parts that need no
;; library: the state of a process, the gate in front of the data and the
;; inputs of the cryptographic primitives.  The connections themselves are in
;; test/par-gnutls-session.el (compared with GNU) and in
;; test/emacs-lib/emacs-tls-ffi-binary-verify.el, both on the runtime.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'emacs-tls-ffi)
(require 'emacs-cc-gnutls-1)
(require 'emacs-cc-gnutls-2)

(defmacro emacs-tls-ffi-test--with-process (process &rest body)
  (declare (indent 1))
  `(let ((,process (make-pipe-process :name "tls-test" :noquery t)))
     (unwind-protect (progn ,@body) (delete-process ,process))))

(ert-deftest emacs-tls-ffi-test/no-library ()
  "Without the foreign calls the library is reported as missing."
  (skip-unless (not (fboundp 'ptr-call)))
  (should-not (emacs-tls-ffi-available-p))
  (should (equal (should-error (emacs-tls-ffi--address "gnutls_init"))
                 '(error "GnuTLS not available"))))

(ert-deftest emacs-tls-ffi-test/data-needs-a-verified-peer ()
  "Every state but a verified, finished session refuses data."
  (emacs-tls-ffi-test--with-process process
    (dolist (state '((nil nil nil 0) (t nil nil 9) (nil t nil 9) (t t nil 6)
                     (t nil t 9) (t nil nil 8)))
      (cl-destructuring-bind (p verified non-blocking stage) state
        (emacs-tls-ffi-put process 'p p)
        (emacs-tls-ffi-put process 'verified verified)
        (emacs-tls-ffi-put process 'non-blocking non-blocking)
        (emacs-tls-ffi-put process 'stage stage)
        (should-error (emacs-tls-ffi-read process 10))
        (should-error (emacs-tls-ffi-write process "x"))))))

(ert-deftest emacs-tls-ffi-test/data-waits-for-the-handshake ()
  "A non-blocking client in its handshake would block."
  (emacs-tls-ffi-test--with-process process
    (emacs-tls-ffi-put process 'p t)
    (emacs-tls-ffi-put process 'non-blocking t)
    (emacs-tls-ffi-put process 'stage 8)
    (should-not (emacs-tls-ffi-read process 10))
    (should (eql 0 (emacs-tls-ffi-write process "x")))))

(ert-deftest emacs-tls-ffi-test/boot-error ()
  "A blocking client signals; a non-blocking one gets a status."
  (emacs-tls-ffi-test--with-process process
    (should (equal (should-error (emacs-tls-ffi--boot-error process "bad %s" "x"))
                   '(error "bad x")))
    (emacs-tls-ffi-put process 'non-blocking t)
    (let* ((seen nil)
           (emacs-tls-ffi-set-status-function (lambda (_p status) (setq seen status))))
      (should-not (emacs-tls-ffi--boot-error process "bad %s" "x"))
      (should (equal seen '(failed "bad x"))))))

(ert-deftest emacs-tls-ffi-test/codes ()
  (should (equal (mapcar #'emacs-tls-ffi--make-error '(0 -28 -52 -10 -53))
                 '(t gnutls-e-again gnutls-e-interrupted gnutls-e-invalid-session -53)))
  (should (equal (mapcar #'emacs-tls-ffi--signed '(0 #xffffffcb #x7fffffff #x100000001))
                 '(0 -53 #x7fffffff 1)))
  (should-error (emacs-tls-ffi--check-memory -25)))

(ert-deftest emacs-tls-ffi-test/strings ()
  (should (equal (emacs-tls-ffi--until-nul "good\0evil") "good"))
  (should (equal (emacs-tls-ffi--until-nul "good") "good"))
  (should (equal (emacs-tls-ffi--lisp-string "\303\251") "é"))
  (should (equal (emacs-tls-ffi--lisp-string "\351") "\351"))
  (should-not (multibyte-string-p (emacs-tls-ffi--lisp-string "abc"))))

(ert-deftest emacs-tls-ffi-test/key-flags ()
  (should (eql 0 (emacs-cc-gnutls-1--key-flag-bits nil)))
  (should (eql #x8101 (emacs-cc-gnutls-1--key-flag-bits
                       '(GNUTLS_PKCS_PLAIN other GNUTLS_PKCS_NULL_PASSWORD
                         GNUTLS_PKCS_PBES2_GOST_CPD)))))

(ert-deftest emacs-tls-ffi-test/crypto-input ()
  (should (equal (emacs-cc-gnutls-2--extract '("abcdef" 1 -1)) '("abcdef" 1 . 5)))
  (should (equal (emacs-cc-gnutls-2--extract '("é" nil nil utf-8)) '("\303\251" 0 . 2)))
  (should (equal (should-error (emacs-cc-gnutls-2--extract '("abc" 2 9)))
                 '(args-out-of-range "abc" 2 9)))
  ;; GNU's ciphers read from the start of the object.
  (should (equal (emacs-cc-gnutls-2--prefix '("abcdef" 2 . 5)) "abc")))

(provide 'emacs-tls-ffi-test)
;;; emacs-tls-ffi-test.el ends here
