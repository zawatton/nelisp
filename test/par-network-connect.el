;;; par-network-connect.el --- make-network-process parity -*- lexical-binding: t; -*-

;; Loopback and unix sockets only.  Port numbers are replaced by PORT.

(defvar par-nc--events nil)

(defun par-nc--port-p (x)
  (and (integerp x) (> x 1023)))

(defun par-nc--clean (value)
  "Return VALUE with port numbers and temporary names made stable."
  (cond
   ((par-nc--port-p value) 'PORT)
   ((processp value) (list 'process (par-nc--clean (process-name value))))
   ((bufferp value) (list 'buffer (par-nc--clean (buffer-name value))))
   ((stringp value)
    (replace-regexp-in-string
     ":[0-9]\\{4,5\\}>" ":PORT>"
     (replace-regexp-in-string "\\`.*par-nc-dir[^/]*" "DIR" value)))
   ((vectorp value) (apply #'vector (mapcar #'par-nc--clean (append value nil))))
   ((consp value) (cons (par-nc--clean (car value)) (par-nc--clean (cdr value))))
   ((and (functionp value) (not (symbolp value))) (quote function))
   (t value)))

(defun par-nc--row (label value)
  (prin1 (cons label (par-nc--clean value)))
  (terpri))

(defmacro par-nc--try (label &rest body)
  `(par-nc--row ,label (condition-case err (progn ,@body)
                         (error (cons 'signalled err)))))

(defun par-nc--wait (predicate)
  (let ((deadline (+ (float-time) 5)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.02))
    (funcall predicate)))

(defun par-nc--sentinel (proc message)
  (push (list (process-name proc) (process-status proc) message) par-nc--events))

(defun par-nc--events ()
  (prog1 (nreverse par-nc--events)
    (setq par-nc--events nil)))

(defun par-nc--cleanup ()
  (dolist (p (process-list))
    (set-process-sentinel p #'ignore)
    (delete-process p))
  (setq par-nc--events nil))

(defun par-nc--server (&rest args)
  (apply #'make-network-process
         (append args (list :name "srv" :server t :sentinel #'par-nc--sentinel))))

(defun par-nc--connect-rows (label server-args client-args)
  "Connect a client to a server and report both, then delete the client."
  (par-nc--try label
    (let* ((srv (apply #'par-nc--server :service t server-args))
           (port (process-contact srv :service))
           (cli (apply #'make-network-process :name "cli" :service port
                       :sentinel #'par-nc--sentinel client-args)))
      (par-nc--row 'first (list (process-status srv) (process-status cli)
                                (process-type cli) (process-live-p cli)))
      (par-nc--wait (lambda () (= (length (process-list)) 3)))
      (par-nc--wait (lambda () (eq (process-status cli) 'open)))
      (accept-process-output nil 0.05)
      (par-nc--row 'events (par-nc--events))
      (par-nc--row 'names (mapcar #'process-name (process-list)))
      (par-nc--row 'server-contact (process-contact srv t))
      (par-nc--row 'client-contact (process-contact cli t))
      (par-nc--row 'keys (list (process-contact cli) (process-contact cli :host)
                               (process-contact cli :remote)
                               (process-contact cli :local)
                               (process-contact cli :nothing)
                               (= (process-contact cli :service) port)))
      (let ((child (car (process-list))))
        (par-nc--row 'child (list (process-contact child)
                                  (process-contact child t)
                                  (process-status child)
                                  (process-buffer child))))
      (delete-process cli)
      (par-nc--wait (lambda () (= (length (process-list)) 1)))
      (par-nc--row 'after (list (process-status cli) (process-live-p cli)
                                (par-nc--events)
                                (mapcar #'process-name (process-list))))
      (delete-process srv)
      (par-nc--row 'gone (list (process-status srv) (par-nc--events)
                               (length (process-list))))
      (delete-process srv)
      (par-nc--row 'twice (par-nc--events))))
  (par-nc--cleanup))

(par-nc--connect-rows 'default nil nil)
(par-nc--connect-rows 'ipv4 '(:family ipv4) '(:family ipv4 :host "127.0.0.1"))
(par-nc--connect-rows 'local-host '(:host local) '(:host local))
;; The family is given: where `localhost' is ::1 first, GNU would listen there.
(par-nc--connect-rows 'name '(:host "localhost" :family ipv4) '(:host "localhost" :family ipv4))
(par-nc--connect-rows 'nowait '(:family ipv4) '(:host "localhost" :nowait t))

;; Service strings, names and error cases.
(par-nc--try 'service-string
  (let* ((srv (par-nc--server :service t :family 'ipv4))
         (cli (make-network-process
               :name "cli" :host "127.0.0.1"
               :service (number-to-string (process-contact srv :service)))))
    (list (process-status cli) (process-contact cli :remote)
          (stringp (process-contact cli :service)))))
(par-nc--cleanup)

(par-nc--try 'same-name
  (let* ((srv (par-nc--server :service t :family 'ipv4))
         (port (process-contact srv :service))
         (a (make-network-process :name "cli" :host 'local :service port))
         (b (make-network-process :name "cli" :host 'local :service port)))
    (list (process-name a) (process-name b)
          (eq (get-process "cli<1>") b))))
(par-nc--cleanup)

(par-nc--try 'refused
  (make-network-process :name "x" :host "127.0.0.1" :service 1))
(par-nc--try 'refused-name
  (make-network-process :name "x" :host "localhost" :service 1 :family 'ipv4))
(par-nc--try 'no-process-left (length (process-list)))
(par-nc--try 'refused-nowait
  (let ((p (make-network-process :name "x" :host "127.0.0.1" :service 1 :nowait t
                                 :sentinel #'par-nc--sentinel)))
    (par-nc--row 'at-once (list (process-status p) (process-live-p p)))
    (par-nc--wait (lambda () (eq (process-status p) 'failed)))
    (accept-process-output nil 0.05)
    (list (process-status p) (process-live-p p) (par-nc--events)
          (process-contact p)
          (condition-case err (process-send-string p "x") (error err))
          (progn (delete-process p) (list (process-status p) (par-nc--events))))))
(par-nc--cleanup)

(par-nc--try 'address-remote
  (let* ((srv (par-nc--server :service t :family 'ipv4))
         (port (process-contact srv :service))
         (cli (make-network-process :name "cli"
                                    :remote (vector 127 0 0 1 port))))
    (list (process-status cli) (process-contact cli)
          (process-contact cli :remote))))
(par-nc--cleanup)

(par-nc--try 'address-local
  (let ((srv (make-network-process :name "srv" :server t
                                   :local [127 0 0 1 0])))
    (list (process-status srv) (process-contact srv :local)
          (process-contact srv))))
(par-nc--cleanup)

(par-nc--try 'bad-address (make-network-process :name "x" :remote [1 2 3]))

(par-nc--try 'busy-port
  (let ((srv (par-nc--server :service t :family 'ipv4 :reuseaddr nil)))
    (make-network-process :name "x" :server t :family 'ipv4
                          :service (process-contact srv :service))))
(par-nc--cleanup)

(par-nc--try 'plist-and-flags
  (let* ((srv (par-nc--server :service t :family 'ipv4
                              :plist '(a 1) :noquery t))
         (cli (make-network-process :name "cli" :host 'local
                                    :service (process-contact srv :service)
                                    :plist '(b 2) :buffer "par-nc-buf")))
    (par-nc--wait (lambda () (= (length (process-list)) 3)))
    (let ((child (car (process-list))))
      (process-put cli 'c 3)
      (list (process-query-on-exit-flag srv) (process-query-on-exit-flag cli)
            (process-query-on-exit-flag child)
            (process-plist srv) (process-plist cli) (process-plist child)
            (process-get cli 'c) (process-get child 'a)
            (process-buffer cli) (eq (get-buffer-process "par-nc-buf") cli)
            (marker-buffer (process-mark cli))
            (set-process-query-on-exit-flag cli nil)
            (process-query-on-exit-flag cli)
            (process-coding-system cli) (process-coding-system child)
            (process-id cli) (process-command cli)
            (process-filter cli) (process-sentinel cli)))))
(par-nc--cleanup)

;; Unix domain sockets.
(let* ((dir (let ((temporary-file-directory "/tmp/")) (make-temp-file "par-nc-dir" t)))
       (path (expand-file-name "s" dir)))
  (par-nc--try 'unix
    (let* ((srv (par-nc--server :family 'local :service path))
           (cli (make-network-process :name "cli" :family 'local :service path
                                      :sentinel #'par-nc--sentinel)))
      (par-nc--wait (lambda () (= (length (process-list)) 3)))
      (accept-process-output nil 0.05)
      (let ((child (car (process-list))))
        (list (process-status srv) (process-status cli) (par-nc--events)
              (mapcar #'process-name (process-list))
              (process-contact srv t) (process-contact cli t)
              (process-contact child t) (process-contact cli)))))
  (par-nc--cleanup)
  (par-nc--try 'unix-in-use
    (make-network-process :name "x" :server t :family 'local :service path))
  (delete-file path)
  (par-nc--try 'unix-missing
    (make-network-process :name "x" :family 'local :service path))
  (par-nc--try 'unix-host
    (make-network-process :name "x" :family 'local :host "h" :service path))
  (par-nc--try 'unix-bad-service
    (make-network-process :name "x" :family 'local :service 3))
  (delete-directory dir t))

;; Lookup errors reach `make-network-process' as GNU signals them.
(dolist (spec '((:host "nohost.invalid." :service 80 :family ipv4)
                (:host "127.0.0.1" :service "no-such-service-name")
                (:host "1.2.3.4" :service 80 :family ipv6)
                (:host "127.0.0.1" :service 80 :family bogus)
                (:host "127.0.0.1" :service 80 :type bogus)
                (:host "127.0.0.1" :service nil)
                (:host 42 :service 80)
                (:host "127.0.0.1" :service 3.5)
                (:service 80 :server t :nowait t)))
  (prin1 (condition-case err
             (progn (delete-process (apply #'make-network-process :name "x" spec))
                    'connected)
           (error
            ;; The lookup message of an unknown name depends on the resolver.
            (if (equal (plist-get spec :host) "nohost.invalid.")
                (list (car err) (car (split-string (cadr err) " ")))
              err))))
  (terpri))
(prin1 (condition-case err (make-network-process :service 80) (error err)))
(terpri)
