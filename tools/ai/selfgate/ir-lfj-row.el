;;; ir-lfj-row.el --- First Japanese language environment call -*- lexical-binding: t; -*-

(defun selfgate-lfj (n)
  "Switch to Japanese once in a fresh process."
  (unless (and (<= 0 n 1) (not (equal current-language-environment "Japanese")))
    (error "lfj requires a fresh process that has not selected Japanese"))
  (when (= n 1)
    (set-language-environment "Japanese")
    (unless (equal current-language-environment "Japanese")
      (error "Japanese language setup did not complete")))
  (princ "IR-ROW-COMPLETE\n"))
