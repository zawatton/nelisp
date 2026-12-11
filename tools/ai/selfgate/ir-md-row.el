;;; ir-md-row.el --- Retrieve three string match spans -*- lexical-binding: t; -*-

(defun selfgate-md (n)
  "Retrieve six integers without matching again."
  (let ((run (byte-compile
              (lambda (n)
                (dotimes (_ n)
                  (setq selfgate-sink (match-data t)))))))
    (set-match-data '(0 6 0 2 2 6))
    (funcall run n)
    (when (and (> n 0) (not (equal selfgate-sink '(0 6 0 2 2 6))))
      (error "Wrong match registers"))
    (princ "IR-ROW-COMPLETE\n")))
