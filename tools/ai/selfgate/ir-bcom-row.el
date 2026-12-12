;;; ir-bcom-row.el --- Measure a local backward syntax scan -*- lexical-binding: t; -*-

(defun selfgate-bcom (n)
  "Find the last line comment after a prefix unrelated to the scan."
  (with-temp-buffer
    (emacs-lisp-mode)
    (dotimes (_ 24)
      (insert "(defun syntax-sample (argument) (list argument \"text\"))\n"))
    (insert "  ")
    (let ((comment (point)))
      (insert ";; Local comment.\n  ")
      (dotimes (_ n)
        (goto-char (point-max))
        (unless (and (forward-comment -1) (= (point) comment))
          (error "Wrong start for the backward comment scan"))))
    (princ "IR-ROW-COMPLETE\n")))
