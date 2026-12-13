;;; ir-oag-row.el --- Org agenda week-build row -*- lexical-binding: t; -*-

(defvar selfgate-oag--fixture-file
  (expand-file-name "../../../bench/census/org-agenda-fixture.el"
                    (file-name-directory (or load-file-name buffer-file-name))))

(defun selfgate-oag (n)
  "Build N weekly Org agendas after a checked fixture/setup build."
  (load selfgate-oag--fixture-file nil t t)
  (let ((directory (make-temp-file "nelisp-oag-" t)))
    (unwind-protect
        (let* ((files (org-agenda-fixture-create directory))
               (setup-week (org-agenda-fixture-view files)))
          (unless (> (length setup-week) 100)
            (error "Org agenda fixture did not produce a nonempty week"))
          (dotimes (_ n)
            (unless (equal (org-agenda-fixture-view files) setup-week)
              (error "Org agenda repeated week differs from setup")))
          (princ "IR-ROW-COMPLETE\n"))
      (delete-directory directory t))))
