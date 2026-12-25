;;; ir-drd-row.el --- Dired 200-file refresh row -*- lexical-binding: t; -*-

(require 'dired)

(defun selfgate-drd (n)
  "Open and refresh a deterministic 200-file Dired listing N times."
  (let* ((directory (selfgate-fixture-path 'directory "drd" "nelisp-selfgate-drd-"))
         (dired-listing-switches "-al")
         (buffer nil))
    (unwind-protect
        (progn
          (dotimes (i 200)
            (with-temp-file (expand-file-name (format "item-%03d.txt" i) directory)
              (insert "row\n")))
          (dotimes (_ n)
            (if (buffer-live-p buffer)
                (with-current-buffer buffer (revert-buffer))
              (setq buffer (dired-noselect directory)))
            (unless (buffer-live-p buffer)
              (error "Dired did not return a live buffer")))
          (when (> n 0)
            (with-current-buffer buffer
              (let ((matches 0))
                (goto-char (point-min))
                (while (< (point) (point-max))
                  (dired-move-to-filename)
                  (let ((name (dired-get-filename nil t)))
                    (when (and name
                               (string-match-p "\\`item-[0-9]+\\.txt\\'"
                                               (file-name-nondirectory name)))
                      (setq matches (1+ matches))))
                  (forward-line 1))
                (unless (= matches 200)
                  (error "Unexpected Dired file count: %d" matches)))))
          (princ "IR-ROW-COMPLETE\n"))
      (when (buffer-live-p buffer) (kill-buffer buffer))
      (delete-directory directory t))))
