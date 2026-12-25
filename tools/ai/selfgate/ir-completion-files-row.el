;;; -*- lexical-binding: t; -*-
;; slowcensus1's synthetic 500-file fixture, isolated from owner files.
(defun selfgate-completion-files (n)
  (let* ((directory (make-temp-file "completion-files" t))
         (default-directory (file-name-as-directory directory)))
    (unwind-protect
        (progn
          (dotimes (i 500)
            (write-region "" nil (format "file-%04d.el" i) nil 'silent))
          (dotimes (_ n)
            (setq selfgate-sink
                  (completion-all-completions "" #'read-file-name-internal nil 0)))
          (when (and (> n 0) (/= (safe-length selfgate-sink) 502))
            (error "Incomplete file candidates")))
      (delete-directory directory t)))
  (princ "IR-ROW-COMPLETE\n"))
