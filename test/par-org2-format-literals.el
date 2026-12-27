;;; par-org2-format-literals.el --- format with multibyte templates and widths -*- lexical-binding: t; -*-

(dolist (x (list (format "漢%02d" 5) (format "日本%-6s|" "ab") (format "漢%5.1f%%終" 3.14159) (format "漢字のみ") (format "%05d漢" -3) (format "漢%x %c%S" 255 ?字 '("あ" 1))
                 (format "%3s|" (propertize "a" 'f 1)) (format "漢%10s|" "字")))
  (princ (format "%S %d %S\n" x (string-bytes x) (multibyte-string-p x))))
(princ (format "%S\n" (list (format "a%%漢\xff%3d" 1) (format (string-to-unibyte "x\377%2d") 1) (format "%2$s漢%1$s" "a" "b"))))
(princ (format "%S\n" (condition-case e (format "漢字 %5" 1) (error e))))
(princ (format "%S\n" (format (concat (propertize "漢字" 'face 'bold) "%3d" (propertize "後" 'x 1)) 2)))
