;;; par-cxnet1-listen.el --- loopback listener service semantics -*- lexical-binding: t; -*-
(let ((server (make-network-process :name "cxnet1-listen" :server t
                                    :host 'local :family 'ipv4 :service t)))
  (unwind-protect
      (prin1 (integerp (process-contact server :service)))
    (delete-process server)))
(terpri)
