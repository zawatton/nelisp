;;; par-cxman4-process-datagram-address.el --- datagram address guard parity -*- lexical-binding: t; -*-
(defun cxman4-process-capture (fn &rest args)
  (condition-case err (apply fn args) (error (list (car err) (cdr err)))))
(let ((process (make-network-process :name "cxman4-stream-server"
                                     :buffer nil :family 'ipv4
                                     :host "127.0.0.1" :service 0 :server t)))
  (unwind-protect
      (prin1 (list (process-type process)
                   (process-datagram-address process)
                   (set-process-datagram-address process '("127.0.0.1" . 4321))
                   (set-process-datagram-address process nil)
                   (cxman4-process-capture #'process-datagram-address 17)
                   (cxman4-process-capture #'set-process-datagram-address 17 nil)))
    (delete-process process)))
(terpri)
