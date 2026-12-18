;;; test-dispatch-ir.el --- ASCII native boundary shape -*- lexical-binding: t; -*-
(require 'cl-lib)
(require 'nelisp-standalone-build)
(let ((boundary (cl-find 'm5_rx_bnd nelisp-standalone--applyfn-m5-helpers :key #'cadr)))
  (unless (and (nelisp-standalone--inline-body-ok-p
                (nth 3 (nelisp-heap-accessors-lower boundary)) 'm5_rx_bnd)
               (nelisp-standalone--no-inline-p 'm5_rx_bnd_wide))
    (error "ASCII boundary must inline while its wide path remains a call")))
