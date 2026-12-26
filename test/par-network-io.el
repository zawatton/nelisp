;;; par-network-io.el --- filters, sentinels, coding and closing -*- lexical-binding: t; -*-

;; Loopback only.  Port numbers are replaced by PORT.

(defvar par-nio--log nil)

(defun par-nio--clean (value)
  (cond
   ((and (integerp value) (> value 1023)) 'PORT)
   ((stringp value)
    (replace-regexp-in-string ":[0-9]\\{4,5\\}>" ":PORT>" value))
   ((consp value) (cons (par-nio--clean (car value)) (par-nio--clean (cdr value))))
   ((processp value) (list 'process (par-nio--clean (process-name value))))
   (t value)))

(defun par-nio--row (label value)
  (prin1 (cons label (par-nio--clean value)))
  (terpri))

(defmacro par-nio--try (label &rest body)
  `(par-nio--row ,label (condition-case err (progn ,@body)
                          (error (cons 'signalled err)))))

(defun par-nio--wait (predicate)
  (let ((deadline (+ (float-time) 5)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.02))
    (funcall predicate)))

(defun par-nio--cleanup ()
  (dolist (p (process-list))
    (set-process-sentinel p #'ignore)
    (delete-process p))
  (dolist (b (buffer-list))
    (when (string-match-p "\\`\\(par-nio\\|srv \\)" (buffer-name b))
      (kill-buffer b)))
  (setq par-nio--log nil))

(defun par-nio--log () (nreverse par-nio--log))

(defun par-nio--buffer (name)
  (with-current-buffer name
    (list (buffer-string) (point))))

(defun par-nio--pair (server-args client-args)
  "Make a connected (SERVER CLIENT CHILD) triple."
  (let* ((srv (apply #'make-network-process :name "srv" :server t :host 'local
                     :family 'ipv4 :service t server-args))
         (cli (apply #'make-network-process :name "cli" :host 'local
                     :service (process-contact srv :service) client-args)))
    (par-nio--wait (lambda () (= (length (process-list)) 3)))
    (list srv cli (car (process-list)))))

(defun par-nio--chunk-filter (_proc string)
  (push (list (string-to-list string) (multibyte-string-p string)) par-nio--log))

(defun par-nio--text-filter (proc string)
  (push (list (process-name proc) string (multibyte-string-p string))
        par-nio--log))

(defun par-nio--sentinel (proc message)
  (push (list (process-name proc) (process-status proc) message
              (process-live-p proc) (process-exit-status proc))
        par-nio--log))

;; Echo server, filter and return value of `accept-process-output'.
(par-nio--try 'echo
  (pcase-let* ((`(,_ ,cli ,_)
                (par-nio--pair
                 (list :filter (lambda (p s) (process-send-string p (upcase s))))
                 (list :filter #'par-nio--text-filter))))
    (let ((sent (process-send-string cli "hello\n"))
          (got (accept-process-output cli 2)))
      (list sent got (par-nio--log) (accept-process-output cli 0.05)
            (accept-process-output nil 0.05)))))
(par-nio--cleanup)

;; Default filter and sentinel: insertion at the process mark.
(par-nio--try 'buffers
  (pcase-let* ((`(,srv ,cli ,child) (par-nio--pair nil (list :buffer "par-nio-c"))))
    (with-current-buffer "par-nio-c" (insert "local ") (goto-char (point-min)))
    (process-send-string child "one\n")
    (accept-process-output cli 2)
    (let ((first (par-nio--buffer "par-nio-c"))
          (mark (marker-position (process-mark cli))))
      (with-current-buffer "par-nio-c" (goto-char (point-max)))
      (process-send-string child "two\n")
      (accept-process-output cli 2)
      (process-send-string cli "up\n")
      (accept-process-output child 2)
      (let ((second (par-nio--buffer "par-nio-c")))
        (delete-process child)
        (par-nio--wait (lambda () (not (eq (process-status cli) 'open))))
        (list first mark second (par-nio--buffer "par-nio-c")
              (with-current-buffer (process-buffer child) (buffer-string))
              (process-status cli) (process-status srv))))))
(par-nio--cleanup)

;; Sentinels on close, from either side, and sending afterwards.
(par-nio--try 'client-closes
  (pcase-let* ((`(,_ ,cli ,child) (par-nio--pair (list :sentinel #'par-nio--sentinel) nil)))
    (par-nio--log)
    (setq par-nio--log nil)
    (delete-process cli)
    (par-nio--wait (lambda () par-nio--log))
    (list (par-nio--log) (process-status child) (length (process-list))
          (condition-case e (process-send-string child "x") (error e))
          (condition-case e (process-send-string cli "x") (error e))
          (condition-case e (process-send-eof child) (error e)))))
(par-nio--cleanup)

(par-nio--try 'server-closes
  (pcase-let* ((`(,_ ,cli ,child)
                (par-nio--pair nil (list :sentinel #'par-nio--sentinel
                                         :filter #'par-nio--text-filter))))
    (process-send-string child "last words")
    (delete-process child)
    (setq par-nio--log nil)
    (par-nio--wait (lambda () (not (eq (process-status cli) 'open))))
    (list (par-nio--log) (process-status cli) (process-live-p cli)
          (condition-case e (process-send-string cli "x") (error e)))))
(par-nio--cleanup)

;; Half-close: `process-send-eof' on a connection.
(par-nio--try 'half-close
  (pcase-let* ((`(,_ ,cli ,child)
                (par-nio--pair (list :sentinel #'par-nio--sentinel
                                     :filter #'par-nio--text-filter)
                               (list :sentinel #'par-nio--sentinel
                                     :filter #'par-nio--text-filter))))
    (setq par-nio--log nil)
    (process-send-string cli "request")
    (let ((value (process-send-eof cli)))
      (par-nio--wait (lambda () (not (eq (process-status child) 'open))))
      (list (eq value cli) (par-nio--log) (process-status child)
            (process-status cli)
            (condition-case e (process-send-string cli "more") (error e))
            (progn (par-nio--wait (lambda () (not (eq (process-status cli) 'open))))
                   (process-status cli))))))
(par-nio--cleanup)

;; Coding systems: UTF-8, DOS line ends, binary and unibyte delivery.
(dolist (coding '(nil utf-8-unix utf-8-dos (utf-8-unix . utf-8-dos) binary
                  no-conversion latin-1 (binary . utf-8-unix)
                  raw-text-unix (raw-text-unix . utf-8-unix) raw-text-dos))
  (par-nio--try (list 'coding coding)
    (pcase-let* ((`(,_ ,cli ,child)
                  (par-nio--pair (list :coding 'binary :filter #'par-nio--chunk-filter)
                                 (append (and coding (list :coding coding))
                                         (list :filter #'par-nio--chunk-filter)))))
      (process-send-string cli "a\u00e9\n")
      (accept-process-output child 2)
      (process-send-string child (unibyte-string 98 195 169 13 10 99))
      (accept-process-output cli 2)
      (list (process-coding-system cli) (par-nio--log))))
  (par-nio--cleanup))

;; A character split across packets is delivered whole.
(par-nio--try 'split-utf-8
  (pcase-let* ((`(,_ ,cli ,child)
                (par-nio--pair (list :coding 'binary)
                               (list :coding 'utf-8 :filter #'par-nio--text-filter))))
    (process-send-string child (unibyte-string 120 227 129))
    (accept-process-output cli 0.3)
    (process-send-string child (unibyte-string 130 121))
    (accept-process-output cli 2)
    (mapconcat #'cadr (par-nio--log) "")))
(par-nio--cleanup)

(par-nio--try 'set-coding
  (pcase-let* ((`(,_ ,cli ,_) (par-nio--pair nil nil)))
    (list (set-process-coding-system cli 'latin-1 'utf-8-unix)
          (process-coding-system cli))))
(par-nio--cleanup)

;; Large transfer to a server in the same process.
(par-nio--try 'large
  (let ((received 0))
    (pcase-let* ((`(,_ ,cli ,_)
                  (par-nio--pair (list :filter (lambda (_p s)
                                                 (setq received (+ received (length s)))))
                                 nil)))
      (process-send-string cli (make-string 1000000 ?z))
      (par-nio--wait (lambda () (= received 1000000)))
      (= received 1000000))))
(par-nio--cleanup)

;; Filters and sentinels can be replaced; they apply at once.
(par-nio--try 'replaced
  (pcase-let* ((`(,_ ,cli ,child)
                (par-nio--pair nil (list :buffer "par-nio-r"))))
    (set-process-filter cli #'par-nio--text-filter)
    (process-send-string child "a")
    (accept-process-output cli 2)
    (set-process-filter cli nil)
    (process-send-string child "b")
    (accept-process-output cli 2)
    (set-process-sentinel cli #'par-nio--sentinel)
    (delete-process cli)
    (list (par-nio--log) (par-nio--buffer "par-nio-r")
          (process-filter child) (process-sentinel child))))
(par-nio--cleanup)

(par-nio--try 'log-function
  (let ((srv (make-network-process
              :name "srv" :server t :host 'local :family 'ipv4 :service t
              :log (lambda (s c m)
                     (push (list (process-name s) (process-name c) m)
                           par-nio--log))
              :sentinel #'par-nio--sentinel)))
    (make-network-process :name "cli" :host 'local
                          :service (process-contact srv :service))
    (par-nio--wait (lambda () (cdr par-nio--log)))
    (par-nio--log)))
(par-nio--cleanup)
