;;; org2-common.el --- Shared helpers for the par-org2 rows -*- lexical-binding: t; -*-

(require 'cl-lib)

(defconst org2-now (encode-time '(0 0 10 26 12 2026 nil nil 0))
  "The frozen clock: Saturday 2026-12-26 10:00:00 UTC.")

(defmacro org2-frozen (&rest body)
  "Run BODY with the clock stopped at `org2-now'."
  (declare (indent 0))
  `(let ((org2--ft (symbol-function 'format-time-string))
         (org2--dt (symbol-function 'decode-time))
         (org2--fl (symbol-function 'float-time)))
     (cl-letf (((symbol-function 'current-time) (lambda () org2-now))
               ;; nil is the present time here too (`org-today', `calendar-current-date').
               ((symbol-function 'time-add)
                (let ((f (symbol-function 'time-add)))
                  (lambda (a b) (funcall f (or a org2-now) (or b org2-now)))))
               ((symbol-function 'time-subtract)
                (let ((f (symbol-function 'time-subtract)))
                  (lambda (a b) (funcall f (or a org2-now) (or b org2-now)))))
               ((symbol-function 'time-less-p)
                (let ((f (symbol-function 'time-less-p)))
                  (lambda (a b) (funcall f (or a org2-now) (or b org2-now)))))
               ((symbol-function 'time-equal-p)
                (let ((f (symbol-function 'time-equal-p)))
                  (lambda (a b) (funcall f (or a org2-now) (or b org2-now)))))
               ((symbol-function 'format-time-string)
                (lambda (f &optional time zone)
                  (funcall org2--ft f (or time org2-now) zone)))
               ((symbol-function 'decode-time)
                (lambda (&optional time zone form)
                  (if form (funcall org2--dt (or time org2-now) zone form)
                    (funcall org2--dt (or time org2-now) zone))))
               ((symbol-function 'float-time)
                (lambda (&optional time)
                  (funcall org2--fl (or time org2-now)))))
       ,@body)))

(defvar org2--dir nil "The directory `org2-dir' made last.")

(defun org2-dir ()
  "Make and return a fresh directory, named as a directory."
  (setq org2--dir (file-name-as-directory (make-temp-file "org2-" t))))

(defun org2-clean (text)
  "Replace what differs on every run in TEXT: the scratch directory and ids."
  (when org2--dir
    (dolist (dir (list org2--dir (abbreviate-file-name org2--dir)))
      (setq text (replace-regexp-in-string (regexp-quote dir) "DIR/" text t t))))
  (let ((case-fold-search nil))
    (replace-regexp-in-string
     "[0-9a-f]\\{8\\}-[0-9a-f]\\{4\\}-[0-9a-f]\\{4\\}-[0-9a-f]\\{4\\}-[0-9a-f]\\{12\\}" "UUID"
     (replace-regexp-in-string "org[0-9a-f]\\{7\\}" "orgX" text t t) t t)))

(defun org2-buffer (label buffer)
  "Print the text of BUFFER under LABEL."
  (princ (format "--- %s\n" label))
  (with-current-buffer buffer
    (princ (org2-clean (buffer-substring-no-properties (point-min) (point-max)))))
  (princ "\n---\n"))

(defun org2-write (file text)
  "Write TEXT to FILE as UTF-8."
  (let ((coding-system-for-write 'utf-8-unix))
    (write-region text nil file nil 'silent)))

(defun org2-show (label value)
  "Print LABEL and VALUE on one row."
  (princ (org2-clean (format "%s: %S\n" label value))))

(defun org2-dump (label file)
  "Print the contents of FILE under LABEL."
  (princ (format "--- %s\n" label))
  (if (file-exists-p file)
      (let ((coding-system-for-read 'utf-8-unix))
        (with-temp-buffer
          (insert-file-contents file)
          (princ (org2-clean (buffer-string)))))
    (princ "(missing)\n"))
  (princ "---\n"))

(defmacro org2-try (label &rest body)
  "Run BODY and print its value, or the error it signals, under LABEL."
  (declare (indent 1))
  `(condition-case err
       (org2-show ,label (progn ,@body))
     (error (org2-show ,label (list 'error err)))))

(provide 'org2-common)
