;;; par-net3-package.el --- package.el with an https archive -*- lexical-binding: t; -*-

;; Loopback only: an archive made here, signed with a key made here, served
;; by fixtures/par-net3-https-server.py.

(load (expand-file-name "fixtures/par-net3-client.el"
                        (file-name-directory load-file-name))
      nil t)
(require 'package)

(defvar par-n3--archive (expand-file-name "archive/" par-n3--dir))
(defvar par-n3--gpg-home (expand-file-name "gpg/" par-n3--dir))

(defun par-n3--gpg (&rest arguments)
  (let ((status (apply #'call-process "gpg" nil nil nil "--homedir" par-n3--gpg-home
                       "--batch" "--yes" "--quiet" "--pinentry-mode" "loopback"
                       "--passphrase" "" arguments)))
    (unless (eql status 0) (error "gpg %S: %S" arguments status))))

(defun par-n3--write (name text)
  (let ((coding-system-for-write 'utf-8-unix))
    (write-region text nil (expand-file-name name par-n3--archive) nil 'silent)))

(defun par-n3--sign (name)
  (let ((file (expand-file-name name par-n3--archive)))
    (par-n3--gpg "--detach-sign" "--output" (concat file ".sig") file)))

(defun par-n3--make-archive ()
  (dolist (dir (list par-n3--archive par-n3--gpg-home))
    (make-directory dir t)
    (set-file-modes dir #o700))
  (par-n3--write
   "archive-contents"
   (prin1-to-string
    '(1 (n3-base . [(1 0) nil "Base package \u65e5\u672c" single nil])
        (n3-main . [(2 1) ((emacs (25 1)) (n3-base (1 0))) "Main package" tar
                    ((:url . "https://example.invalid/"))])
        (n3-unsigned . [(1 0) nil "Without a signature" single nil])
        (n3-forged . [(1 0) nil "With another file's signature" single nil]))))
  (dolist (name '("n3-base" "n3-unsigned" "n3-forged"))
    (par-n3--write
     (concat name "-1.0.el")
     (format ";;; %s.el --- A package \u65e5\u672c  -*- lexical-binding: t; -*-

;; Version: 1.0

;;; Code:

;;;###autoload
(defun %s-hello () \"Say hello.\" (interactive) \"hello from %s \u65e5\u672c\")

(provide '%s)
;;; %s.el ends here
" name name name name name)))
  (let ((dir (expand-file-name "n3-main-2.1" par-n3--archive)))
    (make-directory dir)
    (par-n3--write "n3-main-2.1/n3-main.el"
                   ";;; n3-main.el --- Main  -*- lexical-binding: t; -*-
;;; Code:
(require 'n3-base)
;;;###autoload
(defun n3-main-hello () (concat \"main and \" (n3-base-hello)))
(provide 'n3-main)
;;; n3-main.el ends here
")
    (par-n3--write "n3-main-2.1/n3-main-pkg.el"
                   "(define-package \"n3-main\" \"2.1\" \"Main package\"
  '((emacs \"25.1\") (n3-base \"1.0\")))\n")
    (call-process "tar" nil nil nil "-C" par-n3--archive "-cf"
                  (expand-file-name "n3-main-2.1.tar" par-n3--archive) "n3-main-2.1")
    (delete-directory dir t))
  (par-n3--gpg "--quick-gen-key" "Par Net <par@example.invalid>" "ed25519" "sign" "never")
  (dolist (name '("archive-contents" "n3-base-1.0.el" "n3-main-2.1.tar"
                  "n3-unsigned-1.0.el"))
    (par-n3--sign name))
  (rename-file (expand-file-name "n3-unsigned-1.0.el.sig" par-n3--archive)
               (expand-file-name "n3-forged-1.0.el.sig" par-n3--archive)))

(defmacro par-n3--with-packages (check import &rest body)
  "Run BODY with an empty package directory.
CHECK is `package-check-signature'; IMPORT non-nil trusts the key."
  (declare (indent 2))
  `(let* ((package-user-dir (make-temp-file (expand-file-name "elpa" par-n3--dir) t))
          (package-gnupghome-dir (expand-file-name "gnupg" package-user-dir))
          (package-directory-list nil)
          (package-check-signature ,check)
          (package-archives (list (cons "par" (par-n3--url "/elpa/"))))
          (package-archive-contents nil) (package-alist nil)
          (package-activated-list nil) (package-selected-packages nil)
          (package-pinned-packages nil) (package-quickstart nil)
          (package-native-compile nil) (package--initialized nil)
          (load-path (copy-sequence load-path))
          (custom-file (expand-file-name "custom.el" par-n3--dir))
          (user-init-file nil)
          (inhibit-message t))
     (package-initialize)
     (when ,import
       (package-import-keyring (expand-file-name "key.gpg" par-n3--dir)))
     (unwind-protect (progn ,@body)
       (dolist (feature '(n3-base n3-main n3-unsigned n3-forged))
         (when (featurep feature) (unload-feature feature t))))))

(defun par-n3--files ()
  (sort (mapcar (lambda (f) (file-relative-name f package-user-dir))
                (directory-files-recursively package-user-dir "\\.\\(el\\|elc\\|signed\\)\\'"))
        #'string<))

(defun par-n3--contents ()
  (sort (mapcar (lambda (entry)
                  (let ((desc (cadr entry)))
                    (list (car entry) (package-desc-version desc)
                          (package-desc-kind desc) (package-desc-summary desc)
                          (package-desc-archive desc) (package-desc-status desc))))
                package-archive-contents)
        (lambda (a b) (string< (car a) (car b)))))

(defun par-n3--install (name)
  (condition-case err
      (progn (package-install name) (list name 'installed (and (package-installed-p name) t)))
    (error (list name (par-n3--clean err)))))

(unwind-protect
    (progn
      (make-directory par-n3--archive)
      (par-n3--make-archive)
      (par-n3--gpg "--export" "--output" (expand-file-name "key.gpg" par-n3--dir))
      (par-n3--start (directory-file-name par-n3--archive))
      (par-n3--row 'unsigned-install
        (par-n3--with-packages nil nil
          (package-refresh-contents)
          (list (par-n3--contents)
                (par-n3--install 'n3-main)
                (par-n3--files)
                (n3-main-hello)
                (mapcar #'car package-alist)
                package-activated-list
                (progn (package-refresh-contents t)
                       (par-n3--wait (lambda () (null package--downloads-in-progress)))))))
      (par-n3--row 'signed
        (par-n3--with-packages t t
          (package-refresh-contents)
          (list (length package-archive-contents)
                (par-n3--install 'n3-main)
                (par-n3--install 'n3-forged)
                (par-n3--install 'n3-unsigned)
                (n3-main-hello)
                (par-n3--files)
                (mapcar (lambda (p) (list (car p) (package-desc-signed (cadr p))
                                          (package-desc-status (cadr p))))
                        package-alist))))
      (par-n3--row 'signed-allow-unsigned
        (par-n3--with-packages 'allow-unsigned t
          (package-refresh-contents)
          (list (par-n3--install 'n3-unsigned)
                (par-n3--install 'n3-forged)
                (n3-unsigned-hello))))
      ;; The key is not known.
      (par-n3--row 'signed-no-key
        (par-n3--with-packages t nil
          (list (condition-case err (package-refresh-contents) (error err))
                (length package-archive-contents))))
      (par-n3--row 'async-refresh
        (par-n3--with-packages t t
          (package-refresh-contents t)
          (list (par-n3--wait (lambda () (null package--downloads-in-progress)))
                (length package-archive-contents))))
      (par-n3--row 'wrong-certificate
        (par-n3--with-packages nil nil
          (let ((package-archives
                 (list (cons "par" (par-n3--url "/elpa/" "other")))))
            (list (condition-case err (package-refresh-contents) (error err))
                  package-archive-contents))))
      (par-n3--row 'delete
        (par-n3--with-packages nil nil
          (package-refresh-contents)
          (list (par-n3--install 'n3-base)
                (progn (package-delete (cadr (assq 'n3-base package-alist)) t)
                       (list package-alist (par-n3--files)))))))
  (par-n3--close-all)
  (ignore-errors (call-process "gpgconf" nil nil nil "--homedir" par-n3--gpg-home
                               "--kill" "all"))
  (par-n3--stop))

;;; par-net3-package.el ends here
