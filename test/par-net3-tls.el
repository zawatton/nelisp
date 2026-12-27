;;; par-net3-tls.el --- TLS on live network processes -*- lexical-binding: t; -*-

;; Loopback only.  The peers are in fixtures/par-gnutls-server.py, with a
;; private CA made for this run.  The way up is GNU's own: gnutls.el,
;; network-stream.el and nsm.el.  Port numbers are replaced by PORT.

(require 'cl-lib)
(require 'gnutls)
(require 'nsm)
(require 'network-stream)

(defvar par-n3--dir (file-name-as-directory (make-temp-file "par-n3" t)))
(defvar par-n3--ports nil)
(defvar par-n3--output nil)
(defvar par-n3--events nil)
(defvar par-n3--questions nil)
(defvar par-n3--answer "no")

(setq nsm-settings-file (expand-file-name "nsm" par-n3--dir)
      nsm-trust-local-network nil
      gnutls-verify-error nil
      gnutls-algorithm-priority nil
      gnutls-trustfiles (list (expand-file-name "root.pem" par-n3--dir)))

(defun par-n3--start ()
  (set-file-modes par-n3--dir #o700)
  (call-process "python3" nil 0 nil
                (expand-file-name "fixtures/par-gnutls-server.py"
                                  (file-name-directory load-file-name))
                (directory-file-name par-n3--dir))
  (let ((ports (expand-file-name "ports" par-n3--dir)) (tries 0))
    (while (and (< tries 1200) (not (file-exists-p ports)))
      (setq tries (1+ tries))
      (sleep-for 0.05))
    (with-temp-buffer
      (insert-file-contents ports)
      (while (re-search-forward "^\\(\\S-+\\) \\([0-9]+\\)$" nil t)
        (push (cons (match-string 1) (string-to-number (match-string 2)))
              par-n3--ports)))))

(defun par-n3--port (peer) (cdr (assoc peer par-n3--ports)))

(defun par-n3--clean (value)
  (cond ((and (integerp value) (rassq value par-n3--ports)) 'PORT)
        ((stringp value)
         (replace-regexp-in-string ":[0-9]\\{4,5\\}\\b" ":PORT" value))
        ((processp value) (list 'process (process-name value)))
        ((consp value)
         (cons (par-n3--clean (car value)) (par-n3--clean (cdr value))))
        (t value)))

(defmacro par-n3--row (label &rest body)
  (declare (indent 1))
  `(let ((print-escape-newlines t)
         ;; An error leaves a stream buffer with a live process behind.
         (kill-buffer-query-functions nil))
     (ignore-errors (delete-file nsm-settings-file))
     (setq par-n3--output nil par-n3--events nil par-n3--questions nil
           nsm-temporary-host-settings nil nsm-permanent-host-settings nil)
     (prin1 (par-n3--clean
             (list ,label (condition-case err (progn ,@body)
                            (error (cons 'signalled err))))))
     (terpri)
     (dolist (p (process-list))
       (when (string-prefix-p "par-n3" (process-name p))
         (set-process-sentinel p #'ignore)
         (delete-process p)))))

(defun par-n3--filter (_proc text) (push text par-n3--output))
(defun par-n3--sentinel (proc event)
  (push (list event (process-status proc)) par-n3--events))
(defun par-n3--text () (apply #'concat (reverse par-n3--output)))

(defun par-n3--wait (predicate &optional seconds)
  (let ((end (+ (float-time) (or seconds 10))))
    (while (and (not (funcall predicate)) (< (float-time) end))
      (accept-process-output nil 0.02))
    (and (funcall predicate) t)))

(defun par-n3--watch (process)
  (when process
    (set-process-filter process #'par-n3--filter)
    (set-process-sentinel process #'par-n3--sentinel))
  process)

(defun par-n3--late (late)
  "Make the server answer late if LATE, as `:nowait' connections need."
  (let ((file (expand-file-name "late" par-n3--dir)))
    (if late
        (write-region "" nil file nil 'silent)
      (delete-file file))))

(defun par-n3--open (peer &rest parameters)
  "Open a TLS stream to PEER, with the filter and sentinel of this file."
  (par-n3--late (plist-get parameters :nowait))
  (par-n3--watch
   (apply #'open-network-stream "par-n3" nil "localhost" (par-n3--port peer)
          :type 'tls :coding 'binary parameters)))

;; nsm.el asks nobody in batch mode.  Let it ask, and answer for the user.
(defun par-n3--ask (message _status)
  (push message par-n3--questions)
  par-n3--answer)

(defmacro par-n3--asked (answer &rest body)
  (declare (indent 1))
  `(let ((par-n3--answer ,answer)
         (noninteractive nil)
         (inhibit-message t))
     (cl-letf (((symbol-function 'nsm-query-user) #'par-n3--ask))
       ,@body)))

(defun par-n3--status (process)
  (list (process-status process) (reverse par-n3--events)
        (plist-get (gnutls-peer-status process) :warnings)))

(unwind-protect
    (progn
      (par-n3--start)
      ;; Data.
      (par-n3--row 'hello
        (let ((p (par-n3--open "good")))
          (list (par-n3--status p)
                (progn (process-send-string p "hello\n")
                       (par-n3--wait (lambda () (not (process-live-p p)))))
                (par-n3--text) (par-n3--status p))))
      (par-n3--row 'nowait
        (let* ((p (par-n3--open "good" :nowait t)) (first (process-status p)))
          (list first
                (par-n3--wait (lambda () (not (eq (process-status p) 'connect))))
                (par-n3--status p)
                (progn (process-send-string p "hello\n")
                       (par-n3--wait (lambda () (not (process-live-p p)))))
                (par-n3--text) (par-n3--status p))))
      ;; Sending before the handshake is over waits for it.
      (par-n3--row 'nowait-send-early
        (let ((p (par-n3--open "good" :nowait t)))
          (process-send-string p "hello\n")
          (list (par-n3--wait (lambda () (not (process-live-p p))))
                (par-n3--text) (par-n3--status p))))
      (par-n3--row 'coding
        (let ((p (par-n3--open "good")))
          (set-process-coding-system p 'utf-8-unix 'utf-8-unix)
          (process-send-string p "echo\n")
          (process-send-string p "h\u00e9 \u65e5\u672c\nend\n")
          (list (par-n3--wait (lambda () (not (process-live-p p))))
                (par-n3--text))))
      (par-n3--row 'one-record-in-parts
        (let ((p (par-n3--open "good")))
          (process-send-string p "parts\n")
          (list (par-n3--wait (lambda () (and (not (process-live-p p)) par-n3--events)))
                (reverse par-n3--output) (reverse par-n3--events))))
      ;; One record is more than one read takes: the rest is inside TLS, where
      ;; waiting for the descriptor does not see it.
      (par-n3--row 'pending-inside-tls
        (let* ((read-process-output-max 1000) (p (par-n3--open "good")))
          (process-send-string p "held 9500\n")
          (list (par-n3--wait (lambda () (>= (length (par-n3--text)) 9500)))
                (mapcar #'length (reverse par-n3--output))
                (process-status p)
                (progn (process-send-string p "\n")
                       (par-n3--wait (lambda () (not (process-live-p p)))))
                (reverse par-n3--events))))
      (par-n3--row 'large
        (let ((p (par-n3--open "good")))
          (process-send-string p "big 1500000\n")
          (list (par-n3--wait (lambda () (not (process-live-p p))) 40)
                (let ((text (par-n3--text)))
                  (list (length text) (multibyte-string-p text)
                        (md5 text nil nil 'binary))))))
      (par-n3--row 'large-sent
        (let ((p (par-n3--open "good"))
              (text (apply #'concat (make-list 4000 (number-to-string most-positive-fixnum)))))
          (process-send-string p (format "size %d\n" (* 16 (length text))))
          (dotimes (_ 16) (process-send-string p text))
          (list (par-n3--wait (lambda () (not (process-live-p p))) 40)
                (equal (string-trim (par-n3--text))
                       (secure-hash 'sha256 (apply #'concat (make-list 16 text)))))))
      ;; The end of the stream.
      (dolist (how '("cut" "abrupt"))
        (par-n3--row (list 'end how)
          (let ((p (par-n3--open "good")))
            (process-send-string p (concat how "\n"))
            (list (par-n3--wait (lambda () (not (process-live-p p))))
                  (par-n3--text) (par-n3--status p)
                  (condition-case err (process-send-string p "x\n") (error err))))))
      (par-n3--row 'deleted
        (let ((p (par-n3--open "good")))
          (delete-process p)
          (list (par-n3--status p) (gnutls-get-initstage p)
                (condition-case err (process-send-string p "x") (error err)))))
      (par-n3--row 'process
        (let ((p (par-n3--open "good")))
          (list (process-type p) (process-contact p) (process-contact p :host)
                (and (process-contact p :tls-parameters) t)
                (gnutls-get-initstage p)
                (plist-get (gnutls-peer-status p) :protocol))))
      ;; Verification.  In batch mode the Network Security Manager says no.
      (dolist (peer '("expired" "future" "other" "alone" "incomplete" "revoked"
                      "good" "chain"))
        (par-n3--row (list 'no-user peer)
          (let ((p (par-n3--open peer)))
            (and p (par-n3--status p))))
        (dolist (answer '("no" "session" "always"))
          (par-n3--row (list 'user answer peer)
            (par-n3--asked answer
              (let ((p (par-n3--open peer)))
                (list (and p (progn (process-send-string p "hello\n")
                                    (par-n3--wait (lambda () (not (process-live-p p))))
                                    (list (par-n3--text) (par-n3--status p))))
                      (reverse par-n3--questions)
                      (length nsm-temporary-host-settings)
                      (length nsm-permanent-host-settings)))))))
      (dolist (peer '("expired" "other" "alone" "good"))
        (dolist (answer '("no" "session"))
          (par-n3--row (list 'nowait answer peer)
            (par-n3--asked answer
              (let ((p (par-n3--open peer :nowait t)))
                (par-n3--wait (lambda () (not (eq (process-status p) 'connect))))
                (list (par-n3--status p)
                      (condition-case err
                          (progn (process-send-string p "hello\n")
                                 (par-n3--wait (lambda () (not (process-live-p p)))))
                        (error err))
                      (par-n3--text) (process-exit-status p)
                      (reverse par-n3--questions)))))))
      ;; The second connection asks nothing after "session".
      (par-n3--row 'asked-once
        (par-n3--asked "session"
          (let ((first (par-n3--open "other")))
            (delete-process first)
            (list (length par-n3--questions)
                  (process-status (par-n3--open "other"))
                  (length par-n3--questions)))))
      ;; Errors of gnutls-negotiate itself.
      (dolist (peer '("expired" "other" "alone"))
        (par-n3--row (list 'verify-error peer)
          (let ((gnutls-verify-error t)) (par-n3--status (par-n3--open peer))))
        (par-n3--row (list 'verify-error-nowait peer)
          (let* ((gnutls-verify-error t) (p (par-n3--open peer :nowait t)))
            (par-n3--wait (lambda () (not (eq (process-status p) 'connect))))
            (list (par-n3--status p) (process-exit-status p)
                  (condition-case err (process-send-string p "x") (error err))))))
      (par-n3--row 'trust-file-missing
        (let ((gnutls-trustfiles '("/nonexistent/x.pem")))
          (par-n3--status (par-n3--open "good"))))
      (dolist (keys '((:trustfiles ("/nonexistent/x.pem"))
                      (:trustfiles (1)) (:crlfiles ("/dev/null"))
                      (:priority "NONSENSE") (:keylist (("/dev/null" "/dev/null")))))
        (par-n3--row (list 'boot-error keys)
          (par-n3--late t)
          (let ((p (make-network-process
                    :name "par-n3" :host "127.0.0.1" :service (par-n3--port "good")
                    :nowait t :noquery t :sentinel #'par-n3--sentinel
                    :tls-parameters
                    (append '(gnutls-x509pki :hostname "localhost") keys))))
            (par-n3--wait (lambda () (not (eq (process-status p) 'connect))))
            (list (process-status p) (reverse par-n3--events)
                  (gnutls-get-initstage p) (process-exit-status p)))))
      (dolist (peer '("cut-handshake" "close-first" "clear-text" "refused"))
        (par-n3--row (list 'broken peer)
          (par-n3--status (par-n3--open peer)))
        ;; GNU repeats a handshake that has failed, and dies of SIGPIPE when
        ;; the peer has gone.
        (unless (member peer '("clear-text" "refused"))
          (par-n3--row (list 'broken-nowait peer)
            (let ((p (par-n3--open peer :nowait t)))
              (par-n3--wait (lambda () (not (eq (process-status p) 'connect))) 1)
              (list (process-status p)
                    (reverse par-n3--events)
                    (process-exit-status p))))))
      ;; Without network-stream.el.
      (dolist (tls (list 1 "x" (list 'gnutls-x509pki)
                         (list 'x :hostname "localhost")
                         (list 'gnutls-x509pki :hostname "localhost")))
        (dolist (nowait '(nil t))
          (par-n3--row (list 'tls-parameters tls nowait)
            (par-n3--late nowait)
            (let ((p (make-network-process
                      :name "par-n3" :host "127.0.0.1" :service (par-n3--port "chain")
                      :nowait nowait :tls-parameters tls :noquery t
                      :sentinel #'par-n3--sentinel :filter #'par-n3--filter)))
              (par-n3--wait (lambda () (not (eq (process-status p) 'connect))) 2)
              (list (process-status p) (reverse par-n3--events)
                    (gnutls-get-initstage p) (process-exit-status p))))))
      ;; An open plain connection becomes a TLS one, as after STARTTLS.
      (par-n3--row 'upgrade
        (let ((p (par-n3--watch
                  (open-network-stream "par-n3" nil "localhost" (par-n3--port "good")
                                       :coding 'binary))))
          (list (gnutls-get-initstage p)
                (eq p (gnutls-negotiate :process p :hostname "localhost"
                                        :verify-error t))
                (progn (process-send-string p "hello\n")
                       (par-n3--wait (lambda () (not (process-live-p p)))))
                (par-n3--text) (par-n3--status p)))))
  (write-region "" nil (expand-file-name "stop" par-n3--dir) nil 'silent)
  (sleep-for 0.2)
  (delete-directory par-n3--dir t))

;;; par-net3-tls.el ends here
