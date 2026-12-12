;;; ir-trl-row.el --- Optional Tramp bytecode for the reload fixture -*- lexical-binding: t; -*-

(let ((overlay (getenv "SELFGATE_TRAMP_ELC")))
  (when overlay
    (unless (file-readable-p (expand-file-name "tramp.elc" overlay))
      (error "No tramp.elc in SELFGATE_TRAMP_ELC"))
    (push overlay load-path)))
