;;; nelisp-slow-trip-hook.el --- slow-path tripwire hook  -*- lexical-binding: t; -*-

;; Loaded on first use by the stub `nelisp--slow-trip' in the prelude, so that
;; the hook text is not embedded in the binary.  Redefines `nelisp--slow-trip'.

;; The runtime (nl_slow_trip) calls this only when
;; NELISP_SLOW_TRIP is set: KIND is 1 for an FX activation and 0 for a
;; tree-evaluator closure call; NAME is the called symbol or nil.  Each
;; (KIND . NAME) is reported once.  NELISP_SLOW_TRIP=error signals; any other
;; value logs "fx NAME" / "tree NAME" ("?" when unnamed) to
;; NELISP_SLOW_TRIP_FILE (appended) or to stderr.
(defvar nelisp--slow-trip-seen nil)
(defvar nelisp--slow-trip-anon-count 0)
(defun nelisp--slow-trip (kind name)
  (let* ((table (or nelisp--slow-trip-seen
                    (setq nelisp--slow-trip-seen (make-hash-table :test 'equal))))
         (label (if (eq kind 1) "fx" "tree"))
         (shown (if (and name (symbolp name)) (symbol-name name) "?"))
         (key (concat label " " shown)))
    (when (equal shown "?")
      (setq nelisp--slow-trip-anon-count (1+ nelisp--slow-trip-anon-count)))
    (unless (gethash key table)
      (puthash key t table)
      (if (equal (getenv "NELISP_SLOW_TRIP") "error")
          (error "NELISP_SLOW_TRIP: slow path entered: %s" key)
        (let ((file (getenv "NELISP_SLOW_TRIP_FILE"))
              (line (concat key "\n")))
          (if (and file (> (length file) 0))
              (write-region line nil file t 'silent)
            (mapc #'external-debugging-output (string-to-list line))))))
    nil))

(provide 'nelisp-slow-trip-hook)
;;; nelisp-slow-trip-hook.el ends here
