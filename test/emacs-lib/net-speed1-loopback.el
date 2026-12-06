;;; net-speed1-loopback.el --- local network parity probes -*- lexical-binding: t; -*-

(defvar net-speed1-port (string-to-number (getenv "NET_PORT")))
(defvar net-speed1-received "")
(defvar net-speed1-event nil)

(defun net-speed1-filter (_process chunk)
  (setq net-speed1-received (concat net-speed1-received chunk)))

(defun net-speed1-sentinel (_process event)
  (setq net-speed1-event event))

(defun net-speed1-connect (&optional coding)
  (setq net-speed1-received "" net-speed1-event nil)
  (make-network-process :name "net-speed1" :family 'ipv4 :host "127.0.0.1"
                        :service net-speed1-port :coding (or coding 'binary)
                        :filter #'net-speed1-filter :sentinel #'net-speed1-sentinel
                        :noquery t))

(defun net-speed1-expect (condition name)
  (unless condition (error "net-speed1: %s" name))
  (princ (concat "NET " name "\n")))

(defun net-speed1-drain (process count)
  (let ((until (+ (float-time) 5)))
    (while (and (< (length net-speed1-received) count)
                (eq (process-status process) 'open)
                (< (float-time) until))
      (accept-process-output process .1))))

(let ((process (net-speed1-connect)))
  (unwind-protect
      (progn
        (process-send-string process "parts\n")
        (net-speed1-drain process 3)
        (unless (equal net-speed1-received "abc") (error "missing first part"))
        (process-send-string process "next\n")
        (net-speed1-drain process 6)
        (net-speed1-expect (equal net-speed1-received "abcdef") "partial-reads"))
    (delete-process process)))

(let ((process (net-speed1-connect 'utf-8-unix)))
  (unwind-protect
      (progn
        (process-send-string process "coding\n")
        (net-speed1-drain process 3)
        (net-speed1-expect (equal net-speed1-received "日本語") "coding"))
    (delete-process process)))

(net-speed1-expect
 (condition-case nil
     (let ((net-speed1-port (string-to-number (getenv "NET_REFUSED"))))
       (delete-process (net-speed1-connect))
       nil)
   (file-error t))
 "connection-refused")

(let ((process (net-speed1-connect)))
  (unwind-protect
      (progn
        (process-send-string process "wait\n")
        (let ((start (float-time)))
          (accept-process-output process 1)
          (net-speed1-expect (and (equal net-speed1-received "ok")
                                  (< (- (float-time) start) .6))
                             "reply-wakes-wait")))
    (delete-process process)))

(let ((process (net-speed1-connect)))
  (unwind-protect
      (progn
        (process-send-string process "eof\n")
        (let ((start (float-time)))
          (accept-process-output process 1)
          (net-speed1-expect
           (and (eq (process-status process) 'closed)
                (equal net-speed1-received "")
                (equal net-speed1-event "connection broken by remote peer\n")
                (< (- (float-time) start) .6))
           "eof-wakes-wait")))
    (delete-process process)))

(let ((process (net-speed1-connect)))
  (unwind-protect
      (progn
        (process-send-string process "timeout\n")
        (net-speed1-expect
         (and (not (accept-process-output process .05))
              (eq (process-status process) 'open)
              (equal net-speed1-received ""))
         "timeout"))
    (delete-process process)))

(let ((process (net-speed1-connect)))
  (unwind-protect
      (progn
        (process-send-string process "upload\n")
        (process-send-string process (make-string (* 4 1024 1024) ?z))
        (net-speed1-drain process 6)
        (net-speed1-expect (equal net-speed1-received "stored") "flow-control"))
    (delete-process process)))

(when (fboundp 'emacs-process-events--send-socket)
  (let ((send (symbol-function 'nelisp-socket-send))
        (chunks nil))
    (unwind-protect
        (progn
          (fset 'nelisp-socket-send
                (lambda (_fd chunk)
                  (push chunk chunks)
                  (if (cdr chunks) (string-bytes chunk) 1)))
          (emacs-process-events--send-socket nil 0 "é日")
          (unless (equal (append (car chunks) nil) '(169 230 151 165))
            (error "short write lost a UTF-8 continuation byte")))
      (fset 'nelisp-socket-send send)))
  (let ((ptr (nl-ffi-malloc 6))
        (saved nil))
    (unwind-protect
        (progn
          (nl-ffi-write-bytes-at ptr 2 (unibyte-string 0 128 255))
          (nl-ffi-write-bytes-at ptr 0 "é")
          (setq saved (nl-ffi-read-bytes ptr 5))
          (unless (condition-case nil
                      (progn (nl-ffi-write-bytes-at ptr 13 "é") nil)
                    (error t))
            (error "out-of-bounds FFI write accepted")))
      (nl-ffi-free ptr))
    (unless (and (not (multibyte-string-p saved))
                 (equal (append saved nil) '(195 169 0 128 255)))
      (error "bulk copies did not preserve bytes after release"))))

;;; net-speed1-loopback.el ends here
