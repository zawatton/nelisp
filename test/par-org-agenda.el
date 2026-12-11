;;; par-org-agenda.el --- Org agenda buffer parity corpus -*- lexical-binding: t; -*-

(let* ((root (file-name-directory
              (directory-file-name
               (file-name-directory (or load-file-name buffer-file-name)))))
       (fixture (expand-file-name "bench/census/org-agenda-fixture.el" root))
       (scratch (make-temp-file "par-org-agenda-" t)))
  (load fixture nil t t)
  (let ((text-quoting-style 'grave))
    (unwind-protect
        (dolist (text (org-agenda-fixture-output scratch))
          (princ text)
          (princ "\n---ORG-AGENDA-ROW-END---\n"))
      (delete-directory scratch t))))
