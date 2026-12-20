;;; par-default-text-properties.el --- default-text-properties lookups  -*- lexical-binding: t; -*-
(with-temp-buffer
  (insert "abc" (propertize "def" 'face 'italic) "ghi")
  (dolist (dtp '(nil (face bold) (face bold k 1) (face nil)))
    (let ((default-text-properties dtp))
      (princ (format "%S\n" dtp))
      (dolist (p '(1 2 4 6 7 10))
        (princ (format " %d %S %S %S %S\n" p (get-text-property p 'face) (get-char-property p 'face) (get-text-property p 'k) (text-properties-at p))))
      (princ (format " any %S %S %S %S\n" (text-property-any 1 10 'face 'bold) (text-property-any 1 10 'face 'italic) (text-property-not-all 1 10 'face 'bold) (text-property-not-all 1 4 'face nil)))
      (princ (format " nxt %S %S %S %S\n" (next-single-property-change 1 'face) (next-single-property-change 4 'face) (next-single-property-change 7 'face) (next-single-property-change 1 'face nil 5)))
      (princ (format " prv %S %S %S\n" (previous-single-property-change 10 'face) (previous-single-property-change 7 'face) (previous-single-property-change 4 'face)))
      (princ (format " nxc %S %S %S\n" (next-single-char-property-change 1 'face) (next-single-char-property-change 7 'face) (previous-single-char-property-change 10 'face)))
      (princ (format " prop %S %S\n" (next-property-change 1) (next-char-property-change 1)))
      (princ (format " cpp %S %S\n" (get-pos-property 2 'face) (get-char-property-and-overlay 2 'face))))))
;;; par-default-text-properties.el ends here
