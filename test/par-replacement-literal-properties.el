;;; -*- lexical-binding: t; -*-
(dolist (replacement (list (propertize "xy" 'face 'italic)
                           (lambda (_match) (propertize "X" 'face 'bold))))
  (let* ((result (replace-regexp-in-string "a" replacement "aa" t))
         (i 0) properties)
    (while (< i (length result))
      (push (get-text-property i 'face result) properties)
      (setq i (1+ i)))
    (prin1 (list (substring-no-properties result) (nreverse properties)))
    (terpri)))
(let* ((replacement (unibyte-string 255))
       (result (replace-regexp-in-string "a" replacement "aa" t)))
  (prin1 (list (string-to-list result) (multibyte-string-p result)))
  (terpri))
(prin1 (replace-regexp-in-string "\\(a\\)" "\\1x" "aa" t))
(terpri)

;; Each functional replacement observes the value returned for that match,
;; even when the callback mutates and reuses one string object.
(let ((replacement (copy-sequence "x")) (i 0))
  (prin1 (replace-regexp-in-string
          "a" (lambda (_)
                (aset replacement 0 (+ ?x i))
                (setq i (1+ i))
                replacement)
          "aa" t))
  (terpri))
