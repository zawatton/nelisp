;;; profiler1-org.el --- package load and Org parsing workload -*- lexical-binding: t; -*-

;; Set these paths to source files or to their GNU-compiled .elc counterparts.
(defun profiler1-org-workload ()
  (load (getenv "PROFILER1_DASH") nil t t)
  (load (getenv "PROFILER1_S") nil t t)
  (load (getenv "PROFILER1_ORG") nil t t)
  (require 'org)
  (let ((buffer (find-file-noselect (getenv "PROFILER1_ORG_FILE"))))
    (unwind-protect
        (with-current-buffer buffer
          (let ((step (/ (buffer-size) 50))
                (count 0))
            (dotimes (i 50)
              (goto-char (+ (point-min) (* i step)))
              (when (org-element-at-point)
                (setq count (1+ count))))
            (unless (= count 50)
              (error "Expected 50 Org elements, got %s" count))))
      (kill-buffer buffer)))
  (princ "profiler1-org: 50 elements\n"))

(profiler1-org-workload)
