;;; par-network-ipv6.el --- connections over ::1 -*- lexical-binding: t; -*-

;; Loopback only.  Prints one reason and no rows on a machine without IPv6.
;; Port numbers are replaced by PORT.

(defun par-n6--clean (value)
  (cond
   ((and (integerp value) (> value 1023)) 'PORT)
   ((processp value)
    (list 'process (process-status value)))
   ((consp value) (cons (par-n6--clean (car value)) (par-n6--clean (cdr value))))
   ((vectorp value) (apply #'vector (mapcar #'par-n6--clean value)))
   (t value)))

(defun par-n6--row (label value)
  (let ((print-escape-newlines t))
    (prin1 (cons label (par-n6--clean value))))
  (terpri))

(defun par-n6--available ()
  (condition-case nil
      (progn (delete-process
              (make-network-process :name "probe" :server t :host "::1"
                                    :family 'ipv6 :service t))
             t)
    (error nil)))

(if (not (par-n6--available))
    (par-n6--row 'skipped "no IPv6 loopback on this machine")
  (let* ((received nil)
         (server (make-network-process
                  :name "srv6" :server t :host "::1" :family 'ipv6 :service t
                  :filter (lambda (p s) (process-send-string p (upcase s)))))
         (port (process-contact server :service)))
    (par-n6--row 'server (list (process-status server)
                               (process-contact server :local)))
    (dolist (arguments (list '(:host "::1") '(:host "::1" :family ipv6)
                             '(:host "::1" :nowait t)))
      (setq received nil)
      (let ((client (apply #'make-network-process
                           :name "cli6" :service port
                           :filter (lambda (_p s) (setq received s))
                           arguments)))
        (accept-process-output nil 0.2)
        (process-send-string client "six\n")
        (accept-process-output client 2)
        (par-n6--row (list 'client arguments)
                     (list (process-status client) received
                           (process-contact client :remote)))
        (delete-process client)))
    (delete-process server)))
