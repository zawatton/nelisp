;;; nk-registry.el --- Ordered native form providers -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;; Providers construct dialect data only. Call them at the original insertion
;; site, passing lexical template inputs explicitly; never emit on registration.
(require 'cl-lib)
(defvar nk-registry--providers nil)

(defun nk-registry-register (family builder)
  "Register FAMILY's BUILDER once, without invoking it."
  (when (assq family nk-registry--providers)
    (error "Duplicate native family: %s" family))
  (setq nk-registry--providers
        (append nk-registry--providers (list (cons family builder)))))

(defun nk-registry-forms (family &rest parameters)
  "Construct FAMILY forms at the caller's insertion site using PARAMETERS."
  (let ((provider (assq family nk-registry--providers)))
    (unless provider (error "Unknown native family: %s" family))
    (apply (cdr provider) parameters)))

(provide 'nk-registry)
