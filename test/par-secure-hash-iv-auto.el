;;; par-secure-hash-iv-auto.el --- hashing random bytes -*- lexical-binding: t -*-

;;; Code:

(dolist (arguments '((md5) (md5 -1) (sha1 0) (sha1 100) (sha256 16) (md5 16 nil t)))
  (prin1 (condition-case error
             (let ((digest (apply #'secure-hash (car arguments) 'iv-auto (cdr arguments))))
               (list (length digest) (multibyte-string-p digest)
                     (and (equal (cadr arguments) 0) digest)))
           (error error)))
  (terpri))

;;; par-secure-hash-iv-auto.el ends here
