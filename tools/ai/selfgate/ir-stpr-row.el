;;; ir-stpr-row.el --- Read a string text property -*- lexical-binding: t; -*-

(defun selfgate-stpr (n)
  "Read inside an existing string property run N times."
  (let ((text (make-string 48 ?x))
        (run (byte-compile
              (lambda (text n)
                (dotimes (_ n)
                  (setq selfgate-sink (get-text-property 4 'fixture text)))))))
    (add-text-properties 2 8 '(fixture 1) text)
    (add-text-properties 12 19 '(fixture 2) text)
    (funcall run text n)
    (when (and (> n 0) (not (eq selfgate-sink 1)))
      (error "Wrong string text property"))
    (princ "IR-ROW-COMPLETE\n")))
