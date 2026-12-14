;;; ir-property-read-row.el --- Managed text property reads -*- lexical-binding: t; -*-

(defun selfgate-property-read (n)
  "Read and check native-buffer properties N times."
  (with-temp-buffer
    (insert "word")
    (put-text-property 2 4 'face 'bold)
    (let ((position 2) prop plist)
      (get-text-property position 'face)
      (text-properties-at position)
      (pcf-ir-request 0)
      (dotimes (_ n)
        (setq prop (get-text-property position 'face)
              plist (text-properties-at position)))
      (pcf-ir-request 1)
      (when (> n 0)
        (unless (and (eq prop 'bold) (equal plist '(face bold)))
          (error "Unexpected text property read: %S %S" prop plist)))))
  (princ "IR-ROW-COMPLETE\n"))
