;;; pmc-window.el --- Native self-gate counter windows -*- lexical-binding: t; -*-

;; Both processes execute the same fixture, work and postconditions. Neither
;; counts preparation/cleanup. The control enables then immediately disables
;; at START, counting zero body iterations; the other counts START to END.
;; Subtraction removes the fixed counter-control overhead without subtracting
;; huge, slightly variable setup totals (notably gcl's 320 Org edits/parses).
(declare-function syscall-direct nil (number &rest args))

(defvar selfgate-pmc-control (equal (getenv "SELFGATE_PMC_CONTROL") "1"))
(defvar selfgate-pmc-fd (string-to-number (getenv "SELFGATE_PMC_FD")))
(defvar selfgate-pmc-open nil)
(defvar selfgate-pmc-windows 0)
(defun pcf-ir-request (which)
  (cond
   ((= which 0)
    (when selfgate-pmc-open (error "Nested PMC window"))
    (setq selfgate-pmc-open t)
    (unless (= 0 (syscall-direct 16 selfgate-pmc-fd #x2400 0 0 0 0))
      (error "Could not enable PMC counter"))
    (when selfgate-pmc-control
      (unless (= 0 (syscall-direct 16 selfgate-pmc-fd #x2401 0 0 0 0))
        (error "Could not disable PMC control counter"))))
   ((= which 1)
    (unless selfgate-pmc-control
      (unless (= 0 (syscall-direct 16 selfgate-pmc-fd #x2401 0 0 0 0))
        (error "Could not disable PMC counter")))
    (unless selfgate-pmc-open (error "Unmatched PMC window end"))
    (setq selfgate-pmc-open nil
          selfgate-pmc-windows (1+ selfgate-pmc-windows)))))
(selfgate-run)
(unless (and (not selfgate-pmc-open) (= selfgate-pmc-windows 1))
  (error "Missing or unclosed PMC window"))
(princ (format "PMC-WINDOW-COMPLETE %s\n" (getenv "SELFGATE_N")))
