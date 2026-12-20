;;; par-css-mode-colour.el --- css-mode colours colour values  -*- lexical-binding: t; -*-
(with-temp-buffer
  (insert "a { color: red; background: #123456; border: 1px solid #fff; }\n")
  (css-mode)
  (font-lock-ensure)
  (princ (format "%S\n" major-mode))
  (let ((pos 1) (out nil))
    (while (< pos (point-max))
      (let ((next (or (next-single-property-change pos 'face) (point-max))))
        (push (list pos next (get-text-property pos 'face)) out)
        (setq pos next)))
    (dolist (r (nreverse out))
      (princ (format "%S\n" r)))))
;;; par-css-mode-colour.el ends here
