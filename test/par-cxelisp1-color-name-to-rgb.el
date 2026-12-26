;;; -*- lexical-binding: t; -*-
(require 'color)
(let ((cases '(
  (red . (color-name-to-rgb "red"))
  (green . (color-name-to-rgb "green"))
  (blue . (color-name-to-rgb "blue"))
  (white . (color-name-to-rgb "white"))
  (black . (color-name-to-rgb "black"))
  (hex3 . (color-name-to-rgb "#0f0"))
  (hex6 . (color-name-to-rgb "#ff0000"))
  (hex12 . (color-name-to-rgb "#ffff00000000"))
  (unspecified . (color-name-to-rgb 'unspecified))
  (unspecified-fg . (color-name-to-rgb "unspecified-fg"))
  (missing . (color-name-to-rgb "no-such-color"))
  (wrong-type . (color-name-to-rgb nil))
  )))
  (dolist (case cases)
    (condition-case err
        (princ (format "%S %S\n" (car case) (eval (cdr case))))
      (error (princ (format "%S (error %S %S)\n"
                            (car case) (car err) (cdr err))))))
)
