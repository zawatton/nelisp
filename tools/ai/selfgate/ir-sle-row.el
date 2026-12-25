;;; ir-sle-row.el --- language environment instruction row -*- lexical-binding: t; -*-

(defun selfgate-sle (n)
  "Switch between UTF-8 and Japanese N times through a byte-compiled caller."
  (let ((step (byte-compile '(lambda (language)
                              (set-language-environment language)))))
    ;; Start every count from the same language and warm Japanese's CJK
    ;; width table and feature loading outside the measured switches.
    (funcall step "Japanese")
    (funcall step "UTF-8")
    (dotimes (i n)
      (funcall step (if (= (logand i 1) 0) "UTF-8" "Japanese")))
    (unless (equal current-language-environment (if (= (logand n 1) 0)
                                                   (if (> n 0) "Japanese" "UTF-8")
                                                 "UTF-8"))
      (error "Unexpected language environment after sle"))))
