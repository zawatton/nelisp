;;; ir-tpsame-row.el --- put-text-property over a fontified buffer -*- lexical-binding: t; -*-

(defun selfgate-tpsame (n)
  "Write a value the range already has N times."
  (with-temp-buffer
    (let ((k 0))
      (while (< k 200)
        (insert (propertize "keyword" 'face 'font-lock-keyword-face) " name = "
                (propertize "\"str\"" 'face 'font-lock-string-face) ";\n")
        (setq k (1+ k))))
    (put-text-property 300 310 'face 'bold)
    (let ((i 0))
      (pcf-ir-request 0)
      (while (< i n)
        (put-text-property 300 310 'face 'bold)
        (setq i (1+ i)))
      (pcf-ir-request 1))
    (when (> n 0)
      (unless (eq (get-text-property 305 'face) 'bold)
        (error "Unexpected face %S" (get-text-property 305 'face)))))
  (princ "IR-ROW-COMPLETE\n"))
