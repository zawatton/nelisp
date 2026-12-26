;;; -*- lexical-binding: t; -*-
(let ((cases '(
  (red . (color-values "red"))
  (green . (color-values "green"))
  (blue . (color-values "blue"))
  (unknown . (color-values "no-such-color"))
  (hex3 . (color-values "#f00"))
  (hex6 . (color-values "#ff0000"))
  (hex9 . (color-values "#fff000000"))
  (hex12 . (color-values "#ffff00000000"))
  (rgb-form . (color-values "rgb:1/2/3"))
  (rgb-wide . (color-values "rgb:ffff/0000/8000"))
  (rgbi . (color-values "rgbi:0.5/0.25/1"))
  (invalid . (color-values "#zzzzzz"))
  (wrong-type . (color-values nil))
  (nil-frame . (color-values "#ff0000" nil))
  )))
  (dolist (case cases)
    (condition-case err
        (princ (format "%S %S\n" (car case) (eval (cdr case))))
      (error (princ (format "%S (error %S %S)\n"
                            (car case) (car err) (cdr err))))))
)
