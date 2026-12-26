;;; par-network-stream.el --- GNU's open-network-stream, plain -*- lexical-binding: t; -*-

;; Loopback only.  Port numbers are replaced by PORT.

(require 'network-stream)

(defun par-ns--clean (value)
  (cond
   ((and (integerp value) (> value 1023)) 'PORT)
   ((processp value)
    (list 'process (process-name value) (process-status value)))
   ((consp value) (cons (par-ns--clean (car value)) (par-ns--clean (cdr value))))
   ((vectorp value) (apply #'vector (mapcar #'par-ns--clean value)))
   (t value)))

(defmacro par-ns--try (label &rest body)
  `(progn (let ((print-escape-newlines t)
                (print-escape-control-characters t))
            (prin1 (cons ,label (par-ns--clean
                                 (condition-case err (progn ,@body)
                                   (error (cons 'signalled err)))))))
          (terpri)
          (dolist (p (process-list)) (delete-process p))))

(defun par-ns--server (&optional greeting)
  "Make a loopback server; answer every chunk with \"+OK CHUNK\"."
  (make-network-process
   :name "par-ns-srv" :server t :host 'local :family 'ipv4 :service t
   :sentinel (lambda (p m)
               (when (and greeting (string-prefix-p "open" m))
                 (process-send-string p greeting)))
   :filter (lambda (p s) (process-send-string p (concat "+OK " s)))))

(defun par-ns--port (server) (process-contact server :service))

(defun par-ns--read (proc)
  (let ((deadline (+ (float-time) 5)))
    (while (and (< (float-time) deadline)
                (with-current-buffer (process-buffer proc)
                  (not (string-search "\n" (buffer-string)))))
      (accept-process-output nil 0.02))
    (with-current-buffer (process-buffer proc) (buffer-string))))

(par-ns--try 'autoload
  (list (fboundp 'open-network-stream) (featurep 'network-stream)
        (featurep 'make-network-process '(:nowait t))
        (featurep 'make-network-process '(:family local))))

(dolist (type '(nil plain network))
  (par-ns--try (list 'plain type)
    (let* ((srv (par-ns--server))
           (buf (generate-new-buffer " *par-ns*"))
           (proc (open-network-stream "par-ns" buf "127.0.0.1" (par-ns--port srv)
                                      :type type)))
      (process-send-string proc "hi\n")
      (list proc (process-type proc) (eq (process-buffer proc) buf)
            (par-ns--read proc)
            (process-contact proc :host)
            (process-coding-system proc)))))

(par-ns--try 'no-buffer
  (let* ((srv (par-ns--server))
         (proc (open-network-stream "par-ns" nil "localhost" (par-ns--port srv))))
    (list proc (process-buffer proc) (process-query-on-exit-flag proc))))

(par-ns--try 'service-string
  (let* ((srv (par-ns--server))
         (proc (open-network-stream "par-ns" nil "127.0.0.1"
                                    (number-to-string (par-ns--port srv))
                                    :coding '(utf-8-dos . utf-8-dos))))
    (list proc (process-coding-system proc))))

(par-ns--try 'nowait
  (let* ((srv (par-ns--server))
         (log nil)
         (proc (open-network-stream "par-ns" nil "127.0.0.1" (par-ns--port srv)
                                    :nowait t))
         (first (process-status proc)))
    (set-process-sentinel proc (lambda (_p m) (push m log)))
    (let ((deadline (+ (float-time) 5)))
      (while (and (eq (process-status proc) 'connect) (< (float-time) deadline))
        (accept-process-output nil 0.02)))
    (list first (process-status proc) log)))

(par-ns--try 'return-list
  (let* ((srv (par-ns--server "+OK hello\r\n"))
         (buf (generate-new-buffer " *par-ns*"))
         (result (open-network-stream
                  "par-ns" buf "127.0.0.1" (par-ns--port srv)
                  :return-list t
                  :end-of-command "^\\+OK.*\n"
                  :capability-command "CAPA\r\n")))
    result))

(par-ns--try 'refused
  (let ((port (let* ((srv (par-ns--server))
                     (n (par-ns--port srv)))
                (delete-process srv)
                n)))
    (condition-case err
        (open-network-stream "par-ns" nil "127.0.0.1" port)
      (file-error (list (car err) (cadr err) (caddr err))))))

(par-ns--try 'bad-host
  (open-network-stream "par-ns" nil "nohost.invalid" 80))

(par-ns--try 'bad-type
  (open-network-stream "par-ns" nil "127.0.0.1" 80 :type 'no-such-type))
