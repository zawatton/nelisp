;;; par-net3-tls-missing.el --- no GnuTLS, no connection -*- lexical-binding: t; -*-

;; What a program sees when GnuTLS can't be used, as in a static build or
;; without the library.  Never may anything of it pass in clear text: a
;; listener on the loopback interface reports what it received.  GNU Emacs
;; always has GnuTLS here, so it is told that it has not; NeLisp looks for a
;; library that does not exist.

(require 'cl-lib)
(require 'gnutls)
(require 'network-stream)
(require 'url)
(dolist (name '("http_proxy" "https_proxy" "all_proxy" "no_proxy"))
  (setenv name nil)
  (setenv (upcase name) nil))

(defvar par-n3m--received nil)
(defvar par-n3m--port nil)
;; No program stands in for the library either.
;; GNU builds a native trampoline the first time a primitive is redefined, which
;; needs the toolchain: do it before PATH is emptied.
(cl-letf (((symbol-function 'gnutls-available-p) #'ignore)) nil)
(setq exec-path nil url-show-status nil)
(setenv "PATH" "/nonexistent")

(when (boundp 'emacs-tls-ffi-library-names)
  (setq emacs-tls-ffi-library-names '("libgnutls-missing.so.99")))

(defun par-n3m--clean (value)
  (cond ((eql value par-n3m--port) 'PORT)
        ((stringp value) (replace-regexp-in-string "\\b[0-9]\\{4,5\\}\\b" "PORT" value))
        ((processp value) 'process)
        ((bufferp value) 'buffer)
        ((consp value) (cons (par-n3m--clean (car value)) (par-n3m--clean (cdr value))))
        (t value)))

(defun par-n3m--row (label function)
  (setq par-n3m--received nil)
  (let* ((kill-buffer-query-functions nil)
         (server (make-network-process
                  :name "listener" :server t :service t :host 'local :family 'ipv4
                  :coding 'binary :noquery t
                  :filter (lambda (_p text) (push text par-n3m--received))))
         (par-n3m--port (process-contact server :service))
         (print-escape-newlines t))
    (prin1 (list label
                 (par-n3m--clean
                  (condition-case err (funcall function par-n3m--port)
                    (error (cons 'signalled err))))
                 (progn (accept-process-output nil 0.2) par-n3m--received)))
    (terpri)
    (dolist (p (process-list))
      (set-process-sentinel p #'ignore)
      (delete-process p))))

(defun par-n3m--all ()
  (par-n3m--row 'available (lambda (_) (gnutls-available-p)))
  (dolist (nowait '(nil t))
    (par-n3m--row (list 'open-network-stream nowait)
      (lambda (port)
        (let ((p (open-network-stream "client" (get-buffer-create " *n3m*") "127.0.0.1" port
                                      :type 'tls :nowait nowait)))
          (process-send-string p "secret")
          (process-status p)))))
  (par-n3m--row 'url
    (lambda (port)
      (bufferp (url-retrieve-synchronously (format "https://127.0.0.1:%d/secret" port)
                                           t t 2)))))

(if (fboundp 'emacs-tls-ffi-attach)
    (par-n3m--all)
  (cl-letf (((symbol-function 'gnutls-available-p) #'ignore))
    (par-n3m--all)))

;;; par-net3-tls-missing.el ends here
