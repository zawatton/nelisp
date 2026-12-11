;;; ir-stpa-row.el --- Add a string text property -*- lexical-binding: t; -*-

(defvar selfgate-stpa-strings
  (let (strings)
    (dotimes (_ (string-to-number (getenv "SELFGATE_N")))
      (let ((text (make-string 48 ?x)))
        (add-text-properties 2 8 '(fixture 1) text)
        (add-text-properties 12 19 '(fixture 2) text)
        (push text strings)))
    strings))

(defvar selfgate-stpa-run
  (byte-compile
   (lambda (strings)
     (dolist (text strings)
       (unless (add-text-properties 4 17 '(fixture 1) text)
         (error "Expected a property change"))
       (setq selfgate-sink text)))))

(defun selfgate-stpa (n)
  "Add a property on N independently prepared strings."
  (pcf-ir-request 0)
  (funcall selfgate-stpa-run selfgate-stpa-strings)
  (pcf-ir-request 1)
  (when (and (> n 0)
             (not (equal (list (get-text-property 16 'fixture selfgate-sink)
                               (get-text-property 17 'fixture selfgate-sink))
                         '(1 2))))
    (error "Wrong string text property after add"))
  (princ "IR-ROW-COMPLETE\n"))
