;;; par-cxdef2-secure-hash-sha3.el --- SHA-3 parity -*- lexical-binding: t; -*-

;; Refresh the checkout implementation in prebuilt NeLisp parity runs.
(when (boundp (intern "nelisp-version"))
  (fmakunbound (intern "secure-hash-algorithms"))
  (load (expand-file-name "../packages/emacs-lib-core/src/emacs-cc-fns-2.el"
                       (file-name-directory (or load-file-name buffer-file-name)))
        nil t))

(prin1 (list (secure-hash (intern "sha3-224") "abc")
             (secure-hash (intern "sha3-256") "abc")
             (secure-hash (intern "sha3-384") "abc")
             (memq (intern "sha3-512") (secure-hash-algorithms))))
(terpri)
(prin1 (condition-case err (secure-hash (intern "not-a-hash") "abc")
         (error (list (car err) (cdr err)))))
(terpri)
