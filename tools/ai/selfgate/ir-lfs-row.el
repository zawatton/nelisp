;;; ir-lfs-row.el --- Steady Japanese and English switches -*- lexical-binding: t; -*-

(defun selfgate-lfs (n)
  "Perform N alternating language switches after warming both languages."
  (set-language-environment "Japanese")
  (set-language-environment "English")
  (dotimes (i n)
    (set-language-environment (if (zerop (logand i 1)) "Japanese" "English")))
  (unless (equal current-language-environment (if (zerop (logand n 1)) "English" "Japanese"))
    (error "Unexpected language environment after lfs"))
  (princ "IR-ROW-COMPLETE\n"))
