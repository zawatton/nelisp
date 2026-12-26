;;; standalone-net-loopback-check.el --- sockets on every target -*- lexical-binding: t; -*-

;; Loopback only.  This runs on the bare reader, with nothing loaded but the
;; process adapter, and prints the same lines on Linux and on Windows; see
;; tools/net-wine-loopback.sh.  Every result goes through
;; `nelisp-portable-syscall'.

(defvar snl-dir (or (getenv "NELISP_ROOT") "."))
(load (concat snl-dir "/packages/nelisp-process-adapter/src/nelisp-process-adapter.el") nil t)
(nelisp-net-install-accessors)

(defvar snl-log nil)
(defvar snl-output "")

(defun snl-row (label function)
  (setq snl-log nil snl-output "")
  (princ label)
  (princ ": ")
  (prin1 (condition-case err (funcall function) (error (cons 'signalled err))))
  (terpri))

(defun snl-wait (predicate)
  (let ((end (+ (float-time) 15)))
    (while (and (not (funcall predicate)) (< (float-time) end))
      (accept-process-output nil 0.02))
    (and (funcall predicate) t)))

(defun snl-server (filter &rest more)
  (apply #'make-network-process :name "server" :server t :service t
         :host 'local :family 'ipv4 :coding 'binary :filter filter more))

(defun snl-client (server &rest more)
  (apply #'make-network-process :name "client" :host "127.0.0.1"
         :service (process-contact server :service) :coding 'binary
         :filter (lambda (_p text) (setq snl-output (concat snl-output text)))
         :sentinel (lambda (p event)
                     (setq snl-log (cons (cons (process-status p) event) snl-log)))
         more))

(defun snl-echo (proc text) (process-send-string proc (concat "<" text ">")))

(snl-row "echo"
         (lambda ()
           (let* ((server (snl-server #'snl-echo)) (client (snl-client server)))
             (process-send-string client "hello")
             (prog1 (list (snl-wait (lambda () (equal snl-output "<hello>")))
                          snl-output (process-status client))
               (delete-process client)
               (delete-process server)))))

(snl-row "nowait"
         (lambda ()
           (let* ((server (snl-server #'snl-echo))
                  (client (snl-client server :nowait t))
                  (first (process-status client)))
             (process-send-string client "later")
             (prog1 (list first (snl-wait (lambda () (equal snl-output "<later>")))
                          (reverse snl-log))
               (delete-process client)
               (delete-process server)))))

(snl-row "peer closes"
         (lambda ()
           (let* ((server (snl-server (lambda (p _text)
                                        (process-send-string p "bye")
                                        (delete-process p))))
                  (client (snl-client server)))
             (process-send-string client "x")
             (prog1 (list (snl-wait (lambda () (eq (process-status client) 'closed)))
                          snl-output (reverse snl-log))
               (delete-process server)))))

(snl-row "end of file"
         (lambda ()
           (let* ((seen nil)
                  (server (snl-server (lambda (_p text) (setq seen (concat seen text)))
                                      :sentinel (lambda (_p event)
                                                  (setq seen (concat seen "|" event)))))
                  (client (snl-client server)))
             (process-send-string client "data")
             (process-send-eof client)
             (prog1 (list (snl-wait (lambda () (string-match-p "broken" (or seen ""))))
                          (substring seen (string-match "|open" seen) 10)
                          (and (string-match-p "data|connection broken" seen) t))
               (delete-process client)
               (delete-process server)))))

(snl-row "large, both ways"
         (lambda ()
           (let* ((size 0) (text (make-string 300000 ?x))
                  (server (snl-server (lambda (p part)
                                        (setq size (+ size (length part)))
                                        (when (= size 300000)
                                          (process-send-string p text)))))
                  (client (snl-client server)))
             (process-send-string client text)
             (prog1 (list (snl-wait (lambda () (= (length snl-output) 300000)))
                          size (equal snl-output text))
               (delete-process client)
               (delete-process server)))))

(snl-row "addresses"
         (lambda ()
           (let* ((server (snl-server #'snl-echo)) (client (snl-client server))
                  (local (process-contact client :local))
                  (remote (process-contact client :remote)))
             (prog1 (list (length local) (aref local 0) (aref local 3)
                          (eql (aref remote 4) (process-contact server :service)))
               (delete-process client)
               (delete-process server)))))

(snl-row "options"
         (lambda ()
           (let* ((server (snl-server #'snl-echo :reuseaddr t))
                  (client (snl-client server :keepalive t :linger 2 :oobinline t)))
             (prog1 (process-status client)
               (delete-process client)
               (delete-process server)))))

(defun snl-free-port ()
  (let* ((server (snl-server #'ignore)) (port (process-contact server :service)))
    (delete-process server)
    port))

(snl-row "refused"
         (lambda ()
           (condition-case err
               (make-network-process :name "client" :host "127.0.0.1"
                                     :service (snl-free-port))
             (error (list (car err) (nth 1 err) (nth 2 err))))))

(snl-row "refused, nowait"
         (lambda ()
           (let ((client (make-network-process
                          :name "client" :host "127.0.0.1" :nowait t
                          :service (snl-free-port))))
             (list (snl-wait (lambda () (eq (process-status client) 'failed)))
                   (process-exit-status client)))))

(snl-row "in use"
         (lambda ()
           (let ((server (snl-server #'ignore :reuseaddr nil)))
             (unwind-protect
                 (condition-case err
                     (make-network-process
                      :name "other" :server t :host 'local :family 'ipv4
                      :reuseaddr nil
                      :service (process-contact server :service))
                   (error (list (car err) (nth 1 err) (nth 2 err))))
               (delete-process server)))))

(snl-row "ipv6"
         (lambda ()
           (let* ((server (make-network-process
                           :name "server" :server t :service t :host 'local
                           :family 'ipv6 :coding 'binary :filter #'snl-echo))
                  (client (snl-client server :host "::1" :family 'ipv6)))
             (process-send-string client "six")
             (prog1 (list (snl-wait (lambda () (equal snl-output "<six>")))
                          (length (process-contact client :remote)))
               (delete-process client)
               (delete-process server)))))

(snl-row "name lookup"
         (lambda ()
           (let* ((server (snl-server #'snl-echo))
                  (client (snl-client server :host "localhost" :family 'ipv4)))
             (process-send-string client "name")
             (prog1 (list (snl-wait (lambda () (equal snl-output "<name>")))
                          (and (nelisp-net--c-function "getaddrinfo") t))
               (delete-process client)
               (delete-process server)))))

(snl-row "several clients"
         (lambda ()
           (let* ((server (snl-server #'snl-echo)) (answers nil)
                  (clients (mapcar
                            (lambda (n)
                              (make-network-process
                               :name "client" :host "127.0.0.1" :coding 'binary
                               :service (process-contact server :service)
                               :filter (lambda (_p text)
                                         (setq answers (cons (cons n text) answers)))))
                            '(1 2 3 4 5))))
             (mapc (lambda (c) (process-send-string c "a")) clients)
             (prog1 (list (snl-wait (lambda () (= (length answers) 5)))
                          (sort (mapcar #'car answers) #'<))
               (mapc #'delete-process clients)
               (delete-process server)))))

(snl-row "datagram"
         (lambda ()
           (let* ((server (make-network-process
                           :name "server" :type 'datagram :server t :service t
                           :host 'local :family 'ipv4 :coding 'binary
                           :filter #'snl-echo))
                  (client (snl-client server :type 'datagram)))
             (process-send-string client "packet")
             (prog1 (list (process-status server)
                          (snl-wait (lambda () (equal snl-output "<packet>")))
                          (length (process-datagram-address server))
                          (condition-case err
                              (process-send-string client (make-string 90000 ?x))
                            (error (list (car err) (nth 1 err) (nth 2 err)))))
               (delete-process client)
               (delete-process server)))))

(princ "done\n")
