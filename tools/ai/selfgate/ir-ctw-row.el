;;; ir-ctw-row.el --- Catch a non-local exit -*- lexical-binding: t; -*-

(defun selfgate-ctw (n)
  "Catch the throw from a byte-compiled caller N times."
  (let ((run (byte-compile
              (lambda (n)
                (dotimes (i n)
                  (setq selfgate-sink (catch 'fixture (funcall #'throw 'fixture i))))))))
    (funcall run n)
    (when (and (> n 0) (not (eq selfgate-sink (1- n))))
      (error "Wrong caught value"))
    (princ "IR-ROW-COMPLETE\n")))
