;;; ir-ofv-row.el --- Visit a folded Org file -*- lexical-binding: t; -*-

(require 'org)

(defun selfgate-org-fold-file ()
  "Create 300 top-level sections with startup visibility set by the file."
  (let ((file (make-temp-file "orgfold" nil ".org")))
    (with-temp-file file
      (insert "#+STARTUP: overview\n")
      (dotimes (i 300)
        (insert (format "* Heading %03d\n" i))
        (dotimes (_ 6) (insert (make-string 76 ?x) "\n"))))
    file))

(defun selfgate-ofv (n)
  (let ((file (selfgate-org-fold-file))
        (enable-local-variables nil)
        (enable-local-eval nil))
    (unwind-protect
        (progn
          ;; Load mode dependencies before measuring a fresh visit.
          (kill-buffer (find-file-noselect file))
          (dotimes (i n)
            (pcf-ir-request 0)
            (find-file file)
            (pcf-ir-request 1)
            (unless (and (eq major-mode 'org-mode) (invisible-p 40))
              (error "Expected folded Org file"))
            (kill-buffer (current-buffer)))
          (princ "IR-ROW-COMPLETE\n"))
      (delete-file file))))
