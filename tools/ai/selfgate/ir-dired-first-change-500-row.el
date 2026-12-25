;;; ir-dired-first-change-500-row.el --- Dired 500 with first-change-hook -*- lexical-binding: t; -*-

(defun selfgate-dired-first-change-500 (n)
  "Open a 500-file Dired listing N times after warming, with a change hook."
  (require 'dired)
  (let ((directory (selfgate-fixture-path 'directory "dired-first-change-500"
                                          "selfgate-dired-hook-"))
        (dired-listing-switches "-alh")
        (dired-use-ls-dired t)
        (coding-system-for-read 'utf-8-unix)
        (first-change-hook '(ignore)))
    (unwind-protect
        (progn
          (dotimes (i 500)
            (write-region "" nil (expand-file-name (format "file-%03d" i) directory)
                          nil 'silent))
          (dotimes (_ (1+ n))
            (let ((buffer (dired-noselect directory)))
              (unwind-protect
                  (with-current-buffer buffer
                    (unless (and (dired-goto-file (expand-file-name "file-499" directory))
                                 (equal (dired-get-filename 'no-dir) "file-499"))
                      (error "Dired fixture lost its last filename")))
                (kill-buffer buffer)))))
      (delete-directory directory t)))
  (princ "IR-ROW-COMPLETE\n"))
