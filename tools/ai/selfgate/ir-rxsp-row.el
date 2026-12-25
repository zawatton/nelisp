;;; ir-rxsp-row.el --- repeated string-match-p regexp workload -*- lexical-binding: t; -*-
(defun selfgate-rxsp (n)
  (let ((patterns '("\\`foo" "bar\\'" "[0-9]+" "\\(a\\|b\\)c" "x.*y"
                    "\\.el\\'" "^;" "\\bword\\b"
                    "[[:alpha:]]+-[[:alpha:]]+" "\\`/usr/" "\\cj"
                    "\\(?:ab\\)+"))
        (case-fold-search t))
    (dotimes (_ n)
      (let ((matches 0))
        (dotimes (i 20000)
          (let ((subject (format "str-%d.el abc bar" i)))
            (dolist (regexp patterns)
              (when (string-match-p regexp subject)
                (setq matches (1+ matches))))))
        (unless (= matches 80000)
          (error "Unexpected string-match-p count: %d" matches))))
    (princ "IR-ROW-COMPLETE\n")))
