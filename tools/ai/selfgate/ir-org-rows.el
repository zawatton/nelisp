;;; ir-org-rows.el --- Synthetic Org parse workload -*- lexical-binding: t; -*-

(defvar org-persist-directory)
(defvar selfgate-sink)

(defun selfgate-oep (n)
  "Parse twenty synthetic TODO entries through a byte-compiled caller."
  (require 'org)
  (setq org-persist-directory (getenv "SELFGATE_OEPDIR"))
  (with-temp-buffer
    (org-mode)
    (dotimes (i 20)
      (insert (format "* TODO H%d :t:\nSCHEDULED: <2026-12-08 Tue>\ntext here\n** sub\n- item\n" i)))
    (let ((step (byte-compile
                 '(lambda ()
                    (length (org-element-contents (org-element-parse-buffer)))))))
      (unless (and (byte-code-function-p step) (= (funcall step) 20))
        (error "Unexpected Org parse warm-up"))
      (dotimes (_ n)
        (setq selfgate-sink (funcall step)))
      (when (and (> n 0) (/= selfgate-sink 20))
        (error "Unexpected Org parse result")))))
