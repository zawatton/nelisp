;;; ir-oep-row.el --- Warm Org element parsing workload -*- lexical-binding: t; -*-

(require 'org)
(require 'org-element)

(defconst selfgate-oep-fixture
  (expand-file-name "ir-oep-fixture.org" (file-name-directory load-file-name)))

(defun selfgate-oep (n)
  "Measure N warm parses of the reduced Org census fixture."
  (let ((enable-local-variables nil)
        (enable-local-eval nil)
        (buffer (find-file-noselect selfgate-oep-fixture)))
    (with-current-buffer buffer (org-element-parse-buffer))
    (pcf-ir-request 0)
    (dotimes (_ n)
      (setq selfgate-sink (with-current-buffer buffer (org-element-parse-buffer))))
    (pcf-ir-request 1)
    (when (and (> n 0)
               (not (and (eq (org-element-type selfgate-sink) 'org-data)
                         (= (length (org-element-map selfgate-sink 'headline
                                      #'org-element-type)) 48)
                         (= (length (org-element-map selfgate-sink 'link
                                      #'org-element-type)) 16))))
      (error "Incomplete reduced Org parse"))
    (kill-buffer buffer)
    (princ "IR-ROW-COMPLETE\n")))
