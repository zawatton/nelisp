;;; -*- lexical-binding: t; -*-
(require 'dired)
(require 'ls-lisp)

(defun par-r96-dired-names (directory switches external)
  (let ((ls-lisp-use-insert-directory-program external)
        (process-environment (copy-sequence process-environment))
        buffer files)
    (setenv "LC_ALL" "C")
    (unwind-protect
        (progn
          (setq buffer (dired-noselect directory switches))
          (with-current-buffer buffer
            (goto-char (point-min))
            (while (not (eobp))
              (let ((file (dired-get-filename 'no-dir t)))
                (when file (push file files)))
              (forward-line 1))))
      (when buffer (kill-buffer buffer)))
    (nreverse files)))

(let ((directory (make-temp-file "par-r96-dired-" t))
      (times '(("zeta" . 1600000000000000000) ("beta" . 1600000000800000000)
               ;; Distinct subsecond values avoid depending on readdir order
               ;; when ls-lisp's stable time sort sees equal timestamps.
               ("alpha" . 1600000000100000000) ("gamma" . 1600000000900000000))))
  (unwind-protect
      (progn
        (dolist (entry times)
          (let* ((path (expand-file-name (car entry) directory))
                 (time (cons (cdr entry) 1000000000)))
            (write-region "" nil path nil 'silent)
            (set-file-times path time)
            (let ((attrs (file-attributes path)))
              (prin1 (list (car entry)
                           (time-equal-p time (file-attribute-access-time attrs))
                           (time-equal-p time (file-attribute-modification-time attrs))))
              (terpri))))
        (dolist (settings '(("-Alt --dired" t) ("-Altr --dired" t)
                            ("-Alt" nil) ("-Altr" nil)))
          (prin1 (list settings (apply #'par-r96-dired-names directory settings)))
          (terpri)))
    (delete-directory directory t)))
