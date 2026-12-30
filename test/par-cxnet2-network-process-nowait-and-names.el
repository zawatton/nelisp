;;; par-cxnet2-network-process-nowait-and-names.el --- connect status parity -*- lexical-binding: t; -*-

(let* ((server (make-network-process :name "cxn2-server" :server t
                                    :host 'local :service t :family 'ipv4))
       (port (process-contact server :service)))
  (unwind-protect
      (progn
        (dolist (case '((nowait-local local t)
                        (sync-loopback "127.0.0.1" nil)
                        (nowait-host "localhost" t)))
          (let* ((proc (make-network-process :name "cxn2-client"
                                             :host (nth 1 case)
                                             :service port :family 'ipv4
                                             :nowait (nth 2 case)))
                 (status (process-status proc))
                 (remote (process-contact proc :remote)))
            (prin1 (list (car case) status
                         (and (vectorp remote)
                              (list (aref remote 0) (aref remote 1)
                                    (aref remote 2) (aref remote 3)))))
            (terpri)
            (delete-process proc)))
        (prin1 (list 'bad-host
                     (condition-case err
                         (make-network-process :name "cxn2-bad" :host 42
                                               :service port :family 'ipv4)
                       (error (car err)))))
        (terpri))
    (delete-process server)))
