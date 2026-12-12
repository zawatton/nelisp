;;; ir-ogc-row.el --- Cycle global Org visibility -*- lexical-binding: t; -*-

(load (expand-file-name "ir-ofv-row.el" (file-name-directory load-file-name)) nil t t)

(defun selfgate-ogc (n)
  (let ((file (selfgate-org-fold-file))
        (enable-local-variables nil)
        (enable-local-eval nil)
        (this-command 'org-global-cycle)
        (last-command 'org-global-cycle))
    (unwind-protect
        (progn
          (find-file file)
          (pcf-ir-request 0)
          (dotimes (_ n)
            (dotimes (_ 3) (org-global-cycle)))
          (pcf-ir-request 1)
          (unless (and (eq org-cycle-global-status 'all) (not (invisible-p 40)))
            (error "Incomplete global visibility cycle"))
          (kill-buffer (current-buffer))
          (princ "IR-ROW-COMPLETE\n"))
      (delete-file file))))
