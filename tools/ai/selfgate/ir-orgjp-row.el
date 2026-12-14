;;; ir-orgjp-row.el --- Japanese Org parsing workload -*- lexical-binding: t; -*-

(require 'org)
(require 'org-element)

(defun selfgate-orgmb1-parse (language headings)
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8-unix))
      (insert-file-contents
       (expand-file-name (format "%s%d.org" language headings)
                         (getenv "SELFGATE_ORGMB1_DIR"))))
    (delay-mode-hooks (org-mode))
    (pcf-ir-request 0)
    (setq selfgate-sink (org-element-parse-buffer))
    (pcf-ir-request 1)
    (unless (= headings (length (org-element-map selfgate-sink 'headline
                                                #'org-element-type)))
      (error "Incomplete Org parse"))
    (princ "IR-ROW-COMPLETE\n")))

(defun selfgate-orgjp (n)
  (selfgate-orgmb1-parse "jp" n))
