;;; tier.el --- Allocation pressure and its non-consing control -*- lexical-binding: t; -*-

(defvar g0-tier-i 0)
(defvar g0-tier-n (string-to-number (or (getenv "G0_ITERATIONS") "300000")))
(defvar g0-tier-sink nil)

(defun g0-tier-cons ()
  (while (< g0-tier-i g0-tier-n)
    (setq g0-tier-sink (cons g0-tier-i g0-tier-i)
          g0-tier-i (1+ g0-tier-i))))

(defun g0-tier-control ()
  (while (< g0-tier-i g0-tier-n)
    (setq g0-tier-sink g0-tier-i
          g0-tier-i (1+ g0-tier-i))))
