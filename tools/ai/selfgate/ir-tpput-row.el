;;; ir-tpput-row.el --- put-text-property over a fontified buffer -*- lexical-binding: t; -*-

(defun selfgate-tpput (n)
  "Change a face over ten characters N times."
  (with-temp-buffer
    (let ((k 0))
      (while (< k 200)
        (insert (propertize "keyword" 'face 'font-lock-keyword-face) " name = "
                (propertize "\"str\"" 'face 'font-lock-string-face) ";\n")
        (setq k (1+ k))))
    (put-text-property 300 310 'face 'bold)
    (let ((i 0))
      (put-text-property 100 110 'face 'italic)
      (pcf-ir-request 0)
      (while (< i n)
        (put-text-property 100 110 'face (if (= 0 (% i 2)) 'bold 'italic))
        (setq i (1+ i)))
      (pcf-ir-request 1))
    (when (> n 0)
      (unless (eq (get-text-property 105 'face) 'italic)
        (error "Unexpected face %S" (get-text-property 105 'face)))))
  (princ "IR-ROW-COMPLETE\n"))
