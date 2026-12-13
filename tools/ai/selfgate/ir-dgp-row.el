;;; ir-dgp-row.el --- Per-line display properties in Dired -*- lexical-binding: t; -*-

(load (expand-file-name "ir-dgf-row.el" (file-name-directory load-file-name))
      nil t t)

(defvar selfgate-dgp-pass
  (byte-compile
   (lambda (positions value)
     (dolist (position positions)
       (with-silent-modifications
         (put-text-property (1- position) position 'display value))))))

(defun selfgate-dgp (n)
  "Set display immediately before each of the 500 filenames, N times."
  (selfgate-dired-lines
   (lambda (lines)
     (let ((positions
            (mapcar (lambda (line)
                      (goto-char line)
                      (or (dired-move-to-filename)
                          (error "Dired filename lacks a position")))
                    lines))
           (value " icon "))
       (pcf-ir-request 0)
       (dotimes (_ n)
         (setq value (copy-sequence value))
         (funcall selfgate-dgp-pass positions value))
       (pcf-ir-request 1)
       (when (> n 0)
         (dolist (position positions)
           (unless (and (eq value (get-text-property (1- position) 'display))
                        (null (get-text-property position 'display))
                        (get-text-property position 'dired-filename))
             (error "Incorrect display property around Dired filename")))))))
  (princ "IR-ROW-COMPLETE\n"))
