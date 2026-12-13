;;; ir-dgf-row.el --- Filename lookup across a populated Dired buffer -*- lexical-binding: t; -*-

(defun selfgate-dired-lines (function)
  "Call FUNCTION in a fontified Dired buffer with the 500 file line positions."
  (require 'dired)
  (let ((directory (make-temp-file "selfgate-dired-lines-" t))
        (dired-listing-switches "-alh")
        (dired-use-ls-dired t)
        buffer)
    (unwind-protect
        (progn
          (dotimes (index 500)
            (write-region "" nil (expand-file-name
                                  (format "file-%03d.el" index) directory)
                          nil 'silent))
          (setq buffer (dired-noselect directory))
          (with-current-buffer buffer
            (font-lock-set-defaults)
            (font-lock-default-fontify-buffer)
            (goto-char (point-min))
            (let ((first (dired-goto-file (expand-file-name "file-000.el" directory)))
                  lines)
              (unless first (error "Missing first Dired fixture file"))
              (beginning-of-line)
              (dotimes (_ 500)
                (push (point) lines)
                (forward-line 1))
              (unless (and (eobp)
                           (progn (goto-char (car lines))
                                  (equal (dired-get-filename 'relative 'noerror)
                                         "file-499.el")))
                (error "Incomplete Dired fixture"))
              ;; Filename lookup uses both directory strings. Keep their
              ;; length and punctuation independent of the checkout and TMPDIR.
              (let* ((default-directory "/selfgate-dired-500/")
                     (dired-subdir-alist
                      (list (cons default-directory (cdar dired-subdir-alist)))))
                (funcall function (nreverse lines))))))
      (when buffer (kill-buffer buffer))
      (delete-directory directory t))))

(defvar selfgate-dgf-pass
  (byte-compile
   (lambda (lines)
     (let (names)
       (dolist (line lines)
         (goto-char line)
         (push (dired-get-filename 'relative 'noerror) names))
       names))))

(defun selfgate-dgf (n)
  "Read all 500 filenames in place, N times."
  (selfgate-dired-lines
   (lambda (lines)
     (funcall selfgate-dgf-pass lines)
     (let (names)
       (pcf-ir-request 0)
       (dotimes (_ n)
         (setq names (funcall selfgate-dgf-pass lines)))
       (pcf-ir-request 1)
       (when (> n 0)
         (let ((index 499))
           (dolist (name names)
             (unless (equal name (format "file-%03d.el" index))
               (error "Wrong Dired filename at index %d" index))
             (setq index (1- index)))
           (unless (= index -1) (error "Missing Dired filenames")))))))
  (princ "IR-ROW-COMPLETE\n"))
