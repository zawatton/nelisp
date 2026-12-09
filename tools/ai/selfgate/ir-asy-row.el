;;; ir-asy-row.el --- Repeat the startup walk on a synthetic tree -*- lexical-binding: t; -*-

(let ((directory (file-name-directory load-file-name)))
  (load (expand-file-name "ir-asd-row.el" directory) nil t t)
  (load (expand-file-name "../../../bench/census/addsubdirs1.el" directory) nil t t))

(defun selfgate-asy (n)
  "Measure N repeated walks of a generated 60-package tree."
  (let* ((root (make-temp-file "selfgate-asy-" t))
         (directory (file-name-as-directory root)))
    (unwind-protect
        (selfgate-addsubdirs-workload n (addsubdirs-census-fixture directory) 121)
      (delete-directory root t))))
