;;; par-net3-sockets.el --- datagrams, packets, name lookup -*- lexical-binding: t; -*-

;; `:type' datagram and seqpacket, and the name lookup of a `:nowait'
;; connection.  Loopback and local sockets only; the name that does not exist
;; is refused by the resolver itself (a label has at most 63 bytes), so that
;; no question leaves this machine.

(defvar par-n3s--dir (let ((temporary-file-directory "/tmp/")) (make-temp-file "n3s" t)))
(defvar par-n3s--ports nil "Alist of the port numbers to hide in the output.")

(defun par-n3s--clean (value)
  (cond ((assq value par-n3s--ports) (cdr (assq value par-n3s--ports)))
        ((stringp value)
         (dolist (entry par-n3s--ports)
           (setq value (replace-regexp-in-string
                        (format "\\b%d\\b" (car entry)) (symbol-name (cdr entry))
                        value t t)))
         (replace-regexp-in-string (regexp-quote par-n3s--dir) "DIR" value t t))
        ((processp value) (list 'process (par-n3s--clean (process-name value))))
        ((bufferp value) (list 'buffer (buffer-name value)))
        ((and (functionp value) (not (symbolp value))) 'function)
        ((vectorp value) (vconcat (mapcar #'par-n3s--clean value)))
        ((consp value) (cons (par-n3s--clean (car value)) (par-n3s--clean (cdr value))))
        (t value)))

(defun par-n3s--hide (process name)
  (let ((port (process-contact process :service)))
    (when (integerp port) (push (cons port name) par-n3s--ports))
    process))

(defmacro par-n3s--row (label &rest body)
  (declare (indent 1))
  `(let ((print-escape-newlines t) (kill-buffer-query-functions nil))
     (setq par-n3s--ports nil)
     (prin1 (par-n3s--clean (list ,label (condition-case err (progn ,@body)
                                           (error (cons 'signalled err))))))
     (terpri)
     (dolist (p (process-list))
       (set-process-sentinel p #'ignore)
       (delete-process p))))

(defun par-n3s--wait (done &optional seconds)
  (let ((end (+ (float-time) (or seconds 5))) (value nil))
    (while (and (not (setq value (funcall done))) (< (float-time) end))
      (accept-process-output nil 0.05))
    (and value t)))

(defun par-n3s--local (process)
  "Return the port of the datagram client PROCESS after it has sent."
  (let ((local (process-contact process :local)))
    (and (vectorp local) (aref local (1- (length local))))))

(par-n3s--row 'subfeatures
  (mapcar (lambda (f) (and (featurep 'make-network-process f) t))
          '((:type datagram) (:type seqpacket) (:nowait t) (:family local) (:type stream))))

(par-n3s--row 'bad-type
  (list (condition-case err (make-network-process :name "a" :type 'raw :service 1) (error err))
        (condition-case err (make-network-process :type 'raw) (error err))))

(par-n3s--row 'datagram
  (let* ((log nil)
         (server (par-n3s--hide
                  (make-network-process
                   :name "server" :type 'datagram :server t :host 'local :service t
                   :family 'ipv4 :coding 'binary
                   :sentinel (lambda (p e) (push (list 'sentinel p e) log))
                   :filter (lambda (p text)
                             (push (list 'got text
                                         (equal (process-datagram-address p)
                                                (process-contact p :remote)))
                                   log)
                             (process-send-string p (concat "re:" text))))
                  'PORT))
         (before (list (process-status server) (process-datagram-address server)
                       (process-contact server) (process-contact server :local)
                       (process-contact server :remote) (process-type server)))
         (client (make-network-process
                  :name "client" :type 'datagram :host "127.0.0.1"
                  :service (process-contact server :service) :coding 'binary
                  :filter (lambda (_p text) (push (list 'reply text) log)))))
    (setq before (list before (process-status client) (process-datagram-address client)
                       (process-contact client :remote) (process-contact client :local)))
    (dolist (text '("one" "two" "three"))
      (process-send-string client text)
      (par-n3s--wait (lambda () (equal (car log) (list 'reply (concat "re:" text))))))
    (list before (nreverse log)
          (length (process-list))
          (eq (process-send-eof client) client) (process-status client))))

;; Packets keep their borders, also when several wait.
(par-n3s--row 'datagram-borders
  (let* ((got nil)
         (server (par-n3s--hide
                  (make-network-process
                   :name "server" :type 'datagram :server t :host 'local :service t
                   :family 'ipv4 :coding 'utf-8
                   :filter (lambda (_p text) (push text got)))
                  'PORT))
         (client (make-network-process
                  :name "client" :type 'datagram :host "127.0.0.1" :coding 'utf-8
                  :service (process-contact server :service))))
    (dolist (text '("a" "h\u00e9 \u65e5\u672c" "line\n"))
      (process-send-string client text))
    (process-send-string client (make-string 30000 ?x))
    (par-n3s--wait (lambda () (= (length got) 4)))
    (mapcar (lambda (s) (if (> (length s) 100) (length s) s)) (nreverse got))))

(par-n3s--row 'datagram-buffer
  (let* ((server (par-n3s--hide
                  (make-network-process
                   :name "server" :type 'datagram :server t :host 'local :service t
                   :family 'ipv4 :buffer (generate-new-buffer "n3s"))
                  'PORT))
         (client (make-network-process
                  :name "client" :type 'datagram :host "127.0.0.1"
                  :service (process-contact server :service))))
    (process-send-string client "text")
    (par-n3s--wait (lambda () (with-current-buffer (process-buffer server)
                                (> (buffer-size) 0))))
    (with-current-buffer (process-buffer server) (buffer-string))))

(par-n3s--row 'datagram-too-large
  (let* ((server (par-n3s--hide
                  (make-network-process :name "server" :type 'datagram :server t
                                        :host 'local :service t :family 'ipv4)
                  'PORT))
         (client (make-network-process
                  :name "client" :type 'datagram :host "127.0.0.1"
                  :service (process-contact server :service))))
    (list (condition-case err (process-send-string client (make-string 66000 ?x)) (error err))
          (condition-case err (process-send-string client (make-string 90000 ?x)) (error err))
          (process-status client))))

(par-n3s--row 'datagram-empty
  (let* ((log nil)
         (server (par-n3s--hide
                  (make-network-process
                   :name "server" :type 'datagram :server t :host 'local :service t
                   :family 'ipv4 :filter (lambda (_p text) (push text log))
                   :sentinel (lambda (_p e) (push (list 'sentinel e) log)))
                  'PORT))
         (client (make-network-process
                  :name "client" :type 'datagram :host "127.0.0.1"
                  :service (process-contact server :service))))
    (process-send-string client "")
    (process-send-string client "x")
    (par-n3s--wait (lambda () log))
    (list log (process-status server))))

(par-n3s--row 'set-address
  (let* ((got nil)
         (make (lambda (name)
                 (par-n3s--hide
                  (make-network-process
                   :name name :type 'datagram :server t :host 'local :service t :family 'ipv4
                   :filter (lambda (p text) (push (list (process-name p) text) got)))
                  (intern name))))
         (a (funcall make "a")) (b (funcall make "b"))
         (client (make-network-process
                  :name "client" :type 'datagram :host "127.0.0.1"
                  :service (process-contact a :service)))
         (address (vector 127 0 0 1 (process-contact b :service))))
    (process-send-string client "first")
    (par-n3s--wait (lambda () got))
    (list (set-process-datagram-address client address)
          (process-datagram-address client)
          (process-contact client :remote)
          (progn (process-send-string client "second")
                 (par-n3s--wait (lambda () (= (length got) 2)))
                 got)
          (set-process-datagram-address client [0 0 0 0 0 0 0 1 5])
          (set-process-datagram-address client "path")
          (set-process-datagram-address client 'x)
          (process-datagram-address client)
          (condition-case err (process-datagram-address 'x) (error err))
          (condition-case err (set-process-datagram-address nil address) (error err)))))

;; A server that knows its peer from the start, and explicit addresses.
(par-n3s--row 'datagram-remote
  (let* ((got nil)
         (a (par-n3s--hide
             (make-network-process :name "a" :type 'datagram :server t :host 'local
                                   :service t :family 'ipv4
                                   :filter (lambda (_ text) (push text got)))
             'A))
         (b (par-n3s--hide
             (make-network-process :name "b" :type 'datagram :server t :host 'local
                                   :service t :family 'ipv4
                                   :remote (process-contact a :local))
             'B))
         (c (make-network-process :name "c" :type 'datagram
                                  :remote (process-contact a :local))))
    (process-send-string b "from b")
    (par-n3s--wait (lambda () got))
    (process-send-string c "from c")
    (par-n3s--wait (lambda () (cdr got)))
    (list (process-datagram-address b) (process-contact b :local)
          (process-contact c) (process-contact c :remote) got)))

(par-n3s--row 'datagram-stream-functions
  (let* ((server (par-n3s--hide
                  (make-network-process :name "s" :server t :host 'local :service t
                                        :family 'ipv4)
                  'PORT)))
    (list (process-datagram-address server)
          (set-process-datagram-address server [127 0 0 1 9])
          (stop-process server) (process-status server))))

(par-n3s--row 'datagram-stop
  (let* ((got nil)
         (server (par-n3s--hide
                  (make-network-process :name "s" :type 'datagram :server t :host 'local
                                        :service t :family 'ipv4 :stop t
                                        :filter (lambda (_ text) (push text got)))
                  'PORT))
         (client (make-network-process :name "c" :type 'datagram :host "127.0.0.1"
                                       :service (process-contact server :service))))
    (process-send-string client "x")
    (list (process-status server)
          (progn (accept-process-output nil 0.2) got)
          (progn (continue-process server) (par-n3s--wait (lambda () got)) got)
          (process-status server))))

(par-n3s--row 'datagram-local
  (let* ((got nil) (path (expand-file-name "dgram" par-n3s--dir))
         (server (make-network-process
                  :name "server" :type 'datagram :server t :family 'local :service path
                  :filter (lambda (_ text) (push text got))))
         (client (make-network-process
                  :name "client" :type 'datagram :family 'local :service path)))
    (process-send-string client "over a path")
    (par-n3s--wait (lambda () got))
    (list got (process-contact client :remote) (process-contact client)
          (process-contact server :local) (process-status server)
          (process-datagram-address client))))

(par-n3s--row 'seqpacket
  (let* ((log nil) (path (expand-file-name "seq" par-n3s--dir))
         (server (make-network-process
                  :name "server" :type 'seqpacket :server t :family 'local :service path
                  :coding 'binary
                  :sentinel (lambda (_ e) (push (list 'server-sentinel e) log))
                  :filter (lambda (p text)
                            (push (if (> (length text) 100) (length text) text) log)
                            (when (equal text "last") (process-send-string p "bye")))))
         (client (make-network-process
                  :name "client" :type 'seqpacket :family 'local :service path
                  :coding 'binary
                  :sentinel (lambda (_ e) (push (list 'client-sentinel e) log))
                  :filter (lambda (_ text) (push (list 'client text) log)))))
    (dolist (text (list "a" "bc" (make-string 40000 ?y) "last"))
      (process-send-string client text))
    (par-n3s--wait (lambda () (equal (car log) '(client "bye"))))
    (delete-process client)
    (par-n3s--wait (lambda () (string-match-p "broken" (format "%S" (car log)))))
    (list (process-status server) (process-contact server :type)
          (process-datagram-address server) (nreverse log))))

(par-n3s--row 'seqpacket-large
  (let* ((got 0) (path (expand-file-name "seq2" par-n3s--dir))
         (read-process-output-max 200000)
         (_server (make-network-process
                   :name "server" :type 'seqpacket :server t :family 'local :service path
                   :coding 'binary :filter (lambda (_ text) (setq got (+ got (length text))))))
         (client (make-network-process
                  :name "client" :type 'seqpacket :family 'local :service path
                  :coding 'binary)))
    (process-send-string client (make-string 60000 ?z))
    (par-n3s--wait (lambda () (= got 60000)))
    (list got (process-status client))))

(par-n3s--row 'seqpacket-inet
  (condition-case err
      (make-network-process :name "x" :type 'seqpacket :host "127.0.0.1" :service 9)
    (error (list (car err) (cadr err)))))

;; The lookup of `:nowait' goes on while Emacs works.
(par-n3s--row 'nowait-lookup
  (let* ((log nil)
         (server (par-n3s--hide
                  (make-network-process :name "server" :server t :host 'local :service t
                                        :family 'ipv4
                                        :filter (lambda (p text) (process-send-string p text)))
                  'PORT))
         (client (make-network-process
                  :name "client" :host "localhost" :nowait t :family 'ipv4
                  :service (process-contact server :service)
                  :sentinel (lambda (_ e) (push e log))
                  :filter (lambda (_ text) (push (list 'got text) log))))
         (at-once (list (process-status client)
                        (process-contact client nil t)
                        (process-contact client :remote t)
                        (process-live-p client))))
    (par-n3s--wait (lambda () log))
    (process-send-string client "x")
    (par-n3s--wait (lambda () (cdr log)))
    (list at-once (process-status client) (process-contact client)
          (process-contact client :remote) (nreverse log))))

(par-n3s--row 'nowait-send-waits
  (let* ((got nil)
         (server (par-n3s--hide
                  (make-network-process :name "server" :server t :host 'local :service t
                                        :family 'ipv4
                                        :filter (lambda (_ text) (push text got)))
                  'PORT))
         (client (make-network-process
                  :name "client" :host "localhost" :nowait t :family 'ipv4
                  :service (process-contact server :service))))
    (process-send-string client "sent at once")
    (par-n3s--wait (lambda () got))
    (list got (process-status client))))

(par-n3s--row 'nowait-contact-waits
  (let* ((server (par-n3s--hide
                  (make-network-process :name "server" :server t :host 'local :service t
                                        :family 'ipv4)
                  'PORT))
         (client (make-network-process
                  :name "client" :host "localhost" :nowait t :family 'ipv4
                  :service (process-contact server :service))))
    (process-contact client :remote)))

(let ((host (concat (make-string 70 ?a) ".invalid")))
  (par-n3s--row 'nowait-no-such-name
    (let* ((log nil)
           (client (make-network-process
                    :name "client" :host host :nowait t :service 9
                    :buffer (generate-new-buffer "n3s")
                    :sentinel (lambda (_ e) (push e log))))
           (first (process-status client)))
      (list first (par-n3s--wait (lambda () (not (eq (process-status client) 'connect))))
            (process-status client) (process-exit-status client)
            log (condition-case err (process-send-string client "x") (error err))
            (with-current-buffer (process-buffer client) (buffer-string))
            (and (memq client (process-list)) t)))))

(par-n3s--row 'nowait-delete-during-lookup
  (let* ((log nil)
         (client (make-network-process :name "client" :host "localhost" :nowait t :service 9
                                       :sentinel (lambda (_ e) (push e log)))))
    (delete-process client)
    (accept-process-output nil 0.2)
    (list log (process-status client) (process-list))))

(par-n3s--row 'nowait-bad-service
  (let ((client (make-network-process :name "client" :host "localhost" :nowait t
                                      :service "no-such-service")))
    (list (process-status client)
          (par-n3s--wait (lambda () (not (eq (process-status client) 'connect))))
          (process-status client)
          (condition-case err (process-send-string client "x") (error err)))))

(par-n3s--row 'nowait-many
  (let* ((open 0)
         (server (par-n3s--hide
                  (make-network-process :name "server" :server 60 :host 'local :service t
                                        :family 'ipv4)
                  'PORT)))
    (dotimes (_ 40)
      (make-network-process :name "client" :host "localhost" :nowait t :family 'ipv4
                            :service (process-contact server :service)
                            :sentinel (lambda (_ e) (when (equal e "open\n")
                                                      (setq open (1+ open))))))
    (par-n3s--wait (lambda () (= open 40)))
    open))

(delete-directory par-n3s--dir t)

;;; par-net3-sockets.el ends here
