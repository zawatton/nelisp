;;; par-cxnet2-GNU-NETWORK-PEER-METADATA.el --- accepted peer metadata parity -*- lexical-binding: t; -*-

(defun par-cxpeer--case (label server-host client-host)
  (let (child logs events)
    (let* ((server (make-network-process
                    :name "cxpeer" :server t :host server-host :service t
                    :family 'ipv4
                    :log (lambda (_server proc text)
                           (setq child proc)
                           (push text logs))
                    :sentinel (lambda (_proc text) (push text events))))
           (client (make-network-process
                    :name "cxclient" :host client-host
                    :service (process-contact server :service)
                    :family 'ipv4)))
      (unwind-protect
          (progn
            (let ((deadline (+ (float-time) 3)))
              (while (and (not child) (< (float-time) deadline))
                (accept-process-output nil 0.02))
              (accept-process-output nil 0.05))
            (let* ((remote (and child (process-contact child :remote)))
                   (name (and child
                               (if (fboundp 'process-name)
                                   (process-name child) (aref child 1)))))
              (prin1 (list label
                           (and name
                                (string-match-p
                                 "<127\\.0\\.0\\.1:[0-9]+>" name))
                           (and child (process-contact child :host))
                           (and (vectorp remote)
                                (list (aref remote 0) (aref remote 1)
                                      (aref remote 2) (aref remote 3)))
                           (nreverse logs) (nreverse events)))
              (terpri)))
        (delete-process client)
        (delete-process server)))))

(par-cxpeer--case 'local-symbol 'local "127.0.0.1")
(par-cxpeer--case 'numeric-bind "127.0.0.1" 'local)
(prin1 (list 'bad-host
             (condition-case err
                 (make-network-process :name "cxpeer-bad" :server t
                                       :host 42 :service t :family 'ipv4)
               (error (car err)))))
(terpri)
